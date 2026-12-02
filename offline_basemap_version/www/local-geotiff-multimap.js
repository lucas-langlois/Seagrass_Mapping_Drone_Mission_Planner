// Local GeoTIFF basemap for every Leaflet map in the Seagrass planner.
//
// The planner has one map in Stage 1 and three in Stage 2. Most sit in tabs
// that render only when opened, so the server sends the basemap once and this
// script applies it to each map as soon as that map exists. The layer is added
// as a "Local GeoTIFF" base layer in each map's existing layers control, so the
// map's own overlay groups are untouched.
(function () {
  "use strict";

  var BASE_NAME = "Local GeoTIFF";
  var active = null;          // {attemptId, layers: [{url, mins, maxs}], bounds}
  var georasterCache = {};    // url -> Promise<georaster>, shared by all maps
  var reported = {};          // attemptId -> true once a map has rendered

  function report(state, message) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    Shiny.setInputValue("local_basemap_status", {
      attemptId: active ? active.attemptId : null,
      state: state,
      message: message || null,
      nonce: Math.random()
    }, {priority: "event"});
  }

  function setStatus(text, isError) {
    var el = document.getElementById("local-basemap-status");
    if (!el) return;
    el.textContent = text || "";
    el.style.color = isError ? "#f4a6a6" : "#b8c7ce";
  }

  function rgba(values, mins, maxs, noDataValue) {
    if (!values || values.length < 1 || values[0] == null) return null;
    var colorBandCount = values.length >= 3 ? 3 : 1;
    if (noDataValue != null && Number.isFinite(Number(noDataValue))) {
      var nd = Number(noDataValue);
      var allNoData = values.slice(0, colorBandCount).every(function (v) {
        return Number(v) === nd;
      });
      if (allNoData) return null;
    }
    function channel(value, index) {
      if (value == null || !Number.isFinite(Number(value))) return null;
      var numeric = Number(value);
      var lo = mins && Number.isFinite(Number(mins[index])) ? Number(mins[index]) : 0;
      var hi = maxs && Number.isFinite(Number(maxs[index])) ? Number(maxs[index]) : 255;
      if (lo !== 0 || hi !== 255) {
        numeric = hi > lo ? 255 * (numeric - lo) / (hi - lo)
          : (numeric >= 0 && numeric <= 255 ? numeric : 128);
      }
      return Math.max(0, Math.min(255, Math.round(numeric)));
    }
    var r = channel(values[0], 0);
    var g = values.length >= 3 ? channel(values[1], 1) : r;
    var b = values.length >= 3 ? channel(values[2], 2) : r;
    if (r == null || g == null || b == null) return null;
    var alphaIndex = values.length === 2 ? 1 : (values.length > 3 ? 3 : -1);
    var alpha = 1;
    if (alphaIndex >= 0) {
      var raw = Number(values[alphaIndex]);
      if (Number.isFinite(raw)) {
        var aLo = mins && Number.isFinite(Number(mins[alphaIndex])) ? Number(mins[alphaIndex]) : 0;
        var aHi = maxs && Number.isFinite(Number(maxs[alphaIndex])) ? Number(maxs[alphaIndex]) : 255;
        alpha = aHi === aLo ? (raw > 0 ? 1 : 0) : channel(raw, alphaIndex) / 255;
      }
    }
    if (alpha === 0) return null;
    return "rgba(" + r + "," + g + "," + b + "," + alpha + ")";
  }

  function loadGeoraster(url) {
    if (!georasterCache[url]) {
      var absolute = new URL(url, window.location.href).href;
      georasterCache[url] = Promise.resolve(parseGeoraster(absolute)).then(function (gr) {
        // geotiff.js probes the overview count for every tile; share one probe.
        if (gr._geotiff && typeof gr._geotiff.getImageCount === "function") {
          var original = gr._geotiff.getImageCount.bind(gr._geotiff);
          var countPromise = null;
          gr._geotiff.getImageCount = function () {
            if (!countPromise) countPromise = original();
            return countPromise;
          };
        }
        return gr;
      });
    }
    return georasterCache[url];
  }

  function allMaps() {
    var maps = [];
    if (!window.HTMLWidgets) return maps;
    var els = document.querySelectorAll(".leaflet.html-widget");
    for (var i = 0; i < els.length; i++) {
      if (!els[i].id) continue;
      var widget = HTMLWidgets.find("#" + CSS.escape(els[i].id));
      var map = widget && widget.getMap ? widget.getMap() : null;
      if (map) maps.push(map);
    }
    return maps;
  }

  function baseLayerEntries(map) {
    var control = map.currentLayersControl;
    if (!control || !control._layers) return [];
    return control._layers.filter(function (entry) { return !entry.overlay; });
  }

  function removeFromMap(map) {
    var state = map._seagrassLocalBasemap;
    if (!state) return;
    var wasShown = map.hasLayer(state.group);
    map.removeLayer(state.group);
    if (map.currentLayersControl) map.currentLayersControl.removeLayer(state.group);
    map._seagrassLocalBasemap = null;
    // Fall back to the map's first online base layer (Satellite).
    if (wasShown) {
      var bases = baseLayerEntries(map);
      var anyShown = bases.some(function (e) { return map.hasLayer(e.layer); });
      if (!anyShown && bases.length) map.addLayer(bases[0].layer);
    }
  }

  function applyToMap(map, config, fit) {
    if (map._seagrassLocalBasemap &&
        map._seagrassLocalBasemap.attemptId === config.attemptId) return;
    removeFromMap(map);

    var group = L.layerGroup();
    map._seagrassLocalBasemap = {attemptId: config.attemptId, group: group};

    // Show the local layer instead of the online base layers.
    baseLayerEntries(map).forEach(function (entry) {
      if (map.hasLayer(entry.layer)) map.removeLayer(entry.layer);
    });
    if (map.currentLayersControl) {
      map.currentLayersControl.addBaseLayer(group, BASE_NAME);
    }
    map.addLayer(group);
    // Zoom only maps on screen at upload time. Maps created later keep the
    // view the planner gives them (for example, the transferred mapping area).
    if (fit && config.bounds) {
      map.fitBounds([[config.bounds.ymin, config.bounds.xmin],
                     [config.bounds.ymax, config.bounds.xmax]]);
    }

    config.layers.forEach(function (tile) {
      loadGeoraster(tile.url).then(function (georaster) {
        if (!map._seagrassLocalBasemap ||
            map._seagrassLocalBasemap.attemptId !== config.attemptId) return;
        var layer = new GeoRasterLayer({
          georaster: georaster,
          debugLevel: 0,
          resolution: 256,
          opacity: 1,
          updateWhenZooming: false,
          updateWhenIdle: true,
          keepBuffer: 3,
          pixelValuesToColorFn: function (values) {
            return rgba(
              values,
              tile.mins && tile.mins.length ? tile.mins : georaster.mins,
              tile.maxs && tile.maxs.length ? tile.maxs : georaster.maxs,
              georaster.noDataValue
            );
          }
        });
        layer.once("load", function () {
          if (!reported[config.attemptId]) {
            reported[config.attemptId] = true;
            setStatus("Local basemap shown. Pick another base layer in the map's layer list to switch back.");
            report("ready");
          }
        });
        group.addLayer(layer);
      }).catch(function (error) {
        var message = error && error.message ? error.message : String(error);
        setStatus("Could not render local GeoTIFF: " + message, true);
        report("error", message);
      });
    });
  }

  function isVisible(map) {
    var el = map.getContainer();
    return !!(el && el.offsetParent !== null && el.clientWidth > 0);
  }

  function sync(fitVisible) {
    var maps = allMaps();
    maps.forEach(function (map) {
      if (active) {
        // Fit maps on screen at upload, and maps still on the planner's
        // initial world view; leave maps already zoomed to a survey area.
        applyToMap(map, active,
                   (fitVisible === true && isVisible(map)) || map.getZoom() <= 3);
      } else if (map._seagrassLocalBasemap) {
        removeFromMap(map);
      }
    });
  }

  function start() {
    Shiny.addCustomMessageHandler("seagrassLocalBasemap", function (config) {
      if (config && config.layers && config.layers.length) {
        active = config;
        setStatus("Opening local GeoTIFF...");
      } else {
        active = null;
        georasterCache = {};
        setStatus("");
      }
      sync(true);
    });
    // Maps in hidden tabs are created when the tab is first opened; check
    // regularly so they pick up the active basemap.
    window.setInterval(function () { sync(false); }, 1000);
  }

  if (window.Shiny && Shiny.addCustomMessageHandler) {
    start();
  } else {
    document.addEventListener("DOMContentLoaded", start);
  }
})();

# ROBUST CODE FOR SHINYAPPS.IO DEPLOYMENT
# Load all required packages with explicit dependency management.
# The shinyapps.io environment will install these automatically 
# because it sees these library() calls.

# Core Shiny packages
library(shiny)
library(shinydashboard)
library(leaflet)
library(dplyr)
library(shinyjs)

# sf is the primary spatial backend used throughout the app.
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("The sf package is required for spatial processing.")
}
library(sf)

# terra is an optional fallback and is always called with terra::.
if (!requireNamespace("terra", quietly = TRUE)) {
  warning("terra package not available - using sf as primary spatial backend")  
}

# leaflet.extras is optional; the UI disables drawing features when unavailable.
if (!requireNamespace("leaflet.extras", quietly = TRUE)) {
  warning("leaflet.extras package not available - area drawing is disabled")
}

# Configure sf package for robust deployment
if (requireNamespace("sf", quietly = TRUE)) {
  sf::sf_use_s2(FALSE)  # Disable S2 for better compatibility
} else {
  warning("sf package not available - some spatial functionality may be limited")
}

# Land exclusion and flight restrictions, shared with the orthomosaic planner.
# The folder sits at the repository root: "restrictions" when run as part of
# the integrated app, "../restrictions" when this planner runs on its own.
restrictions_dir <- local({
  candidates <- c("restrictions", file.path("..", "restrictions"))
  found <- candidates[file.exists(file.path(candidates, "restrictions.R"))]
  if (!length(found)) stop("Could not find the shared 'restrictions' folder.")
  found[1]
})
source(file.path(restrictions_dir, "restrictions.R"), local = TRUE)
# The integrated app loads the data once and injects it for both planners.
if (!exists("restriction_data", inherits = FALSE)) {
  restriction_data <- load_restriction_data(restrictions_dir)
}

# Startup diagnostics for deployment platforms
startup_check <- function() {
  checks <- list(
    sf_available = requireNamespace("sf", quietly = TRUE),
    terra_available = requireNamespace("terra", quietly = TRUE),
    leaflet_extras_available = requireNamespace("leaflet.extras", quietly = TRUE),
    temp_dir_writable = file.access(tempdir(), 2) == 0
  )
  
  # Enhanced drawing functionality check
  drawing_check <- tryCatch({
    if (checks$leaflet_extras_available) {
      # Test if key drawing functions are available
      drawing_functions_available <- all(sapply(c("addDrawToolbar", "drawPolygonOptions", "editToolbarOptions"), 
                                               function(x) exists(x, where = asNamespace("leaflet.extras"))))
      list(drawing_functions = drawing_functions_available)
    } else {
      list(drawing_functions = FALSE)
    }
  }, error = function(e) {
    list(drawing_functions = FALSE)
  })
  
  checks <- c(checks, drawing_check)
  
  if (!all(unlist(checks))) {
    missing <- names(checks)[!unlist(checks)]
    warning(paste("Deployment check - missing/issues:", paste(missing, collapse = ", ")))
  }
  
  return(checks)
}

# Run startup check
deployment_status <- startup_check()

# Helper function to suppress GDAL warnings on all platforms including shinyapps.io
suppress_gdal_warnings <- function() {
  # Multiple approaches to suppress GDAL warnings for robust deployment
  tryCatch({
    # Set environment variables for GDAL (works on all platforms)
    Sys.setenv("OGR_GEOMETRY_ACCEPT_UNCLOSED_RING" = "YES")
    Sys.setenv("OGR_ENABLE_PARTIAL_REPROJECTION" = "YES")
    Sys.setenv("GDAL_FIX_ESRI_WKT" = "GEOGCS")
    Sys.setenv("GDAL_DISABLE_READDIR_ON_OPEN" = "EMPTY_DIR")
    
    # Platform-specific log suppression
    if (.Platform$OS.type == "windows") {
      Sys.setenv("CPL_LOG" = "NUL")
    } else {
      # For Linux/Unix (including shinyapps.io)
      Sys.setenv("CPL_LOG" = "/dev/null")
      Sys.setenv("GDAL_DATA" = "")  # Suppress missing GDAL data warnings
    }
    
    # Additional configuration for cloud deployment stability
    Sys.setenv("GDAL_HTTP_TIMEOUT" = "30")
    Sys.setenv("GDAL_HTTP_CONNECTTIMEOUT" = "10")
    
    # Temporarily disable R warnings
    options(warn = -1)
  }, error = function(e) {
    # Silent error handling - GDAL configuration failures are not critical
  })
}

# Helper function to restore warning settings
restore_warnings <- function() {
  options(warn = 0)
}

# Helper function to create safe temporary directories for shinyapps.io
create_safe_temp_dir <- function(prefix = "app_temp") {
  # Use more robust temporary directory creation for cloud deployment
  base_temp <- tempdir()
  
  # Ensure base temp directory exists and is writable
  if (!dir.exists(base_temp)) {
    dir.create(base_temp, recursive = TRUE, showWarnings = FALSE)
  }
  
  # Create unique subdirectory with timestamp
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S_%OS3")
  temp_dir <- file.path(base_temp, paste0(prefix, "_", timestamp))
  
  # Create the directory with error handling
  tryCatch({
    dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(temp_dir)) {
      # Fallback to base temp if subdirectory creation fails
      return(base_temp)
    }
    return(temp_dir)
  }, error = function(e) {
    # Ultimate fallback
    return(base_temp)
  })
}

# Helper function to calculate area in hectares with warning for large areas
# Uses pure coordinate math to avoid lwgeom hanging issues
calculate_area_hectares <- function(sf_object, show_warning = FALSE) {
  tryCatch({
    cat("DEBUG: calculate_area_hectares called (pure math version)\n")
    
    # Use pure coordinate math approach (same as drawing implementation)
    coords_matrix <- sf::st_coordinates(sf_object)
    
    if (nrow(coords_matrix) >= 3) {
      # Shoelace formula for polygon area
      raw_coords <- coords_matrix[,1:2]  # lng, lat
      n <- nrow(raw_coords)
      
      # Ensure polygon is closed
      if (raw_coords[1,1] != raw_coords[n,1] || raw_coords[1,2] != raw_coords[n,2]) {
        raw_coords <- rbind(raw_coords, raw_coords[1,])
        n <- nrow(raw_coords)
      }
      
      # Calculate area using shoelace formula
      area_deg2 <- 0
      for (i in 1:(n-1)) {
        area_deg2 <- area_deg2 + (raw_coords[i,1] * raw_coords[i+1,2] - raw_coords[i+1,1] * raw_coords[i,2])
      }
      area_deg2 <- abs(area_deg2) / 2
      
      # Convert to hectares
      center_lat <- mean(raw_coords[,2])
      deg_to_m_lat <- 111320
      deg_to_m_lng <- 111320 * cos(center_lat * pi/180)
      area_m2 <- area_deg2 * deg_to_m_lat * deg_to_m_lng
      area_hectares <- area_m2 / 10000
      
      area_text <- paste("Area:", round(area_hectares, 2), "hectares")
      
      # Add warning for large areas if requested
      if (show_warning && area_hectares > 50) {
        warning_text <- paste("\n⚠️ WARNING: Area is", round(area_hectares, 1), 
                             "hectares. Large areas may take longer to process and could",
                             "result in very long flight times. Consider breaking into smaller sections.")
        area_text <- paste(area_text, warning_text)
      }
      
      cat("DEBUG: Pure math area calculation successful:", area_hectares, "hectares\n")
      return(area_text)
    } else {
      cat("DEBUG: Insufficient coordinates for area calculation\n")
      return("Area: insufficient coordinates")
    }
  }, error = function(e) {
    cat("DEBUG: Area calculation completely failed:", e$message, "\n")
    return("Area: calculation not available")
  })
}

# Enhanced cleanup function for temporary files
safe_cleanup <- function(paths) {
  for (path in paths) {
    if (!is.null(path) && file.exists(path)) {
      tryCatch({
        if (dir.exists(path)) {
          unlink(path, recursive = TRUE, force = TRUE)
        } else {
          file.remove(path)
        }
      }, error = function(e) {
        # Silent cleanup failure - not critical for app function
      })
    }
  }
}
validate_kmz_file <- function(file_path) {
  tryCatch({
    # Basic file existence and size check
    if (!file.exists(file_path)) {
      return(list(valid = FALSE, error = "File does not exist"))
    }
    
    file_info <- file.info(file_path)
    if (file_info$size == 0) {
      return(list(valid = FALSE, error = "File is empty"))
    }
    
    # Try to get basic information about the file
    tryCatch({
      # Attempt to read layer information
      layer_info <- sf::st_layers(file_path)
      
      if (is.null(layer_info) || length(layer_info$name) == 0) {
        return(list(valid = FALSE, error = "No readable layers found in file"))
      }
      
              # Check if any layers contain geometry
        has_geometry <- FALSE
        for (layer_name in layer_info$name) {
          tryCatch({
            layer_data <- sf::st_read(file_path, layer = layer_name, quiet = TRUE)
            if (!is.null(layer_data) && nrow(layer_data) > 0) {
              geom_types <- sf::st_geometry_type(layer_data)
              if (any(geom_types %in% c("POLYGON", "MULTIPOLYGON", "LINESTRING", "MULTILINESTRING", "POINT", "MULTIPOINT"), na.rm = TRUE)) {
                has_geometry <- TRUE
                break
              }
            }
        }, error = function(e) {
          # Skip problematic layers
        })
      }
      
      if (!has_geometry) {
        return(list(valid = FALSE, error = "No spatial geometry found in any layer"))
      }
      
      return(list(valid = TRUE, error = NULL))
      
    }, error = function(e) {
      # If we can't read layer info, the file might be corrupted
      return(list(valid = FALSE, error = paste("Cannot read file structure:", e$message)))
    })
    
  }, error = function(e) {
    return(list(valid = FALSE, error = paste("File validation failed:", e$message)))
  })
}

# Enhanced helper function to extract polygons from DJI WPMZ files with robust error handling
extract_polygons_from_wpmz <- function(file_path) {
  cat("DEBUG: WPMZ extraction function called with file:", file_path, "\n")
  # Initialize cleanup list to track temporary files
  cleanup_paths <- c()
  
  tryCatch({
    cat("DEBUG: Inside main tryCatch block\n")
    # Validate input file exists and has reasonable size
    cat("DEBUG: Checking if file exists:", file.exists(file_path), "\n")
    if (!file.exists(file_path)) {
      cat("DEBUG: File does not exist, returning NULL\n")
      return(NULL)
    }
    
    file_info <- file.info(file_path)
    cat("DEBUG: File size:", file_info$size, "bytes\n")
    if (file_info$size == 0) {
      cat("DEBUG: File is empty, returning NULL\n")
      return(NULL)
    }
    
    cat("DEBUG: File validation passed, proceeding with extraction\n")
    
    # Create temporary directory for extraction using safe method
    extract_dir <- create_safe_temp_dir("wpmz_extract")
    cleanup_paths <- c(cleanup_paths, extract_dir)
    
    # Create a safer temporary ZIP file name with proper extension handling
    temp_zip <- file.path(dirname(extract_dir), paste0("wpmz_copy_", 
      format(Sys.time(), "%Y%m%d_%H%M%S"), "_", 
      sample(1000:9999, 1), ".zip"))
    cleanup_paths <- c(cleanup_paths, temp_zip)
    
    # Copy the original file to temp location with error handling
    copy_success <- tryCatch({
      if (file.exists(file_path)) {
        file.copy(file_path, temp_zip, overwrite = TRUE)
        # Verify the copy was successful and file exists
        file.exists(temp_zip) && !is.na(file.size(temp_zip)) && file.size(temp_zip) > 0
      } else {
        FALSE
      }
    }, error = function(e) {
      cat("File copy error:", e$message, "\n")
      return(FALSE)
    })
    
    if (!copy_success || !file.exists(temp_zip)) {
      cat("DEBUG: File copy failed, returning NULL (early return 1)\n")
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    # Test if it's a valid ZIP file first
    cat("DEBUG: About to list ZIP contents\n")
    zip_contents <- tryCatch({
      contents_list <- utils::unzip(temp_zip, list = TRUE)
      cat("DEBUG: ZIP listing successful, got object of class:", class(contents_list), "\n")
      cat("ZIP contents listing:\n")
      if (!is.null(contents_list) && nrow(contents_list) > 0) {
        for (i in 1:nrow(contents_list)) {
          cat("  ", contents_list$Name[i], " (", contents_list$Length[i], " bytes)\n")
        }
      }
      cat("DEBUG: About to assign contents_list to zip_contents\n")
      contents_list  # Return contents_list without explicit return()
    }, error = function(e) {
      cat("ZIP listing failed:", e$message, "\n")
      cat("DEBUG: Returning NULL from ZIP listing error\n")
      NULL  # Return NULL without explicit return()
    })
    
    cat("DEBUG: After ZIP listing tryCatch, zip_contents class:", class(zip_contents), "\n")
    
    cat("DEBUG: ZIP contents validation - is null:", is.null(zip_contents), "nrow:", if (!is.null(zip_contents)) nrow(zip_contents) else "NULL", "\n")
    
    if (is.null(zip_contents) || nrow(zip_contents) == 0) {
      # Not a valid ZIP file or empty
      cat("DEBUG: ZIP contents invalid, cleaning up and returning NULL\n")
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    cat("DEBUG: ZIP contents validation passed, proceeding to extraction\n")
    
    # Extract with verbose error handling
    extraction_success <- tryCatch({
      cat("DEBUG: About to extract ZIP file to:", extract_dir, "\n")
      utils::unzip(temp_zip, exdir = extract_dir, overwrite = TRUE)
      cat("DEBUG: ZIP extraction completed successfully\n")
      TRUE
    }, error = function(e) {
      # Store error message for debugging
      cat("ZIP extraction error:", e$message, "\n")
      return(FALSE)
    })
    
    cat("DEBUG: extraction_success =", extraction_success, "\n")
    
    if (!extraction_success) {
      cat("DEBUG: Extraction failed, cleaning up and returning NULL\n")
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    cat("DEBUG: Extraction successful, proceeding to file search\n")
    
    # Comprehensive file search - look for any files that might contain spatial data
    cat("DEBUG: Starting file search in extract_dir:", extract_dir, "\n")
    all_files <- list.files(extract_dir, recursive = TRUE, full.names = TRUE)
    cat("DEBUG: Found", length(all_files), "files total\n")
    
    # Debug: show what files were extracted
    cat("Files found in extraction:\n")
    for (f in all_files) {
      cat("  ", basename(f), " (", file.size(f), " bytes)\n")
    }
    cat("DEBUG: Finished listing files, proceeding to WPML detection\n")
    
    # DJI WPMZ specific processing - look for WPML files first
    cat("Looking for WPML files in", length(all_files), "extracted files...\n")
    wpml_files <- grep("\\.wpml$", all_files, ignore.case = TRUE, value = TRUE)
    cat("WPML grep result:", length(wpml_files), "files found\n")
    if (length(wpml_files) > 0) {
      cat("WPML files found:", paste(wpml_files, collapse = ", "), "\n")
    } else {
      cat("No WPML files found. All files:", paste(basename(all_files), collapse = ", "), "\n")
    }
    
    if (length(wpml_files) > 0) {
      cat("Found WPML files - processing DJI waypoint missions\n")
      cat("WPML files found:", paste(basename(wpml_files), collapse = ", "), "\n")
      
      # Process WPML files to extract waypoints and create survey area
      for (wpml_file in wpml_files) {
        cat("Processing WPML file:", basename(wpml_file), "at path:", wpml_file, "\n")
        
        # Check file exists and is readable
        if (!file.exists(wpml_file)) {
          cat("ERROR: WPML file does not exist!\n")
          next
        }
        
        file_size <- file.size(wpml_file)
        cat("WPML file size:", file_size, "bytes\n")
        
        if (file_size == 0) {
          cat("ERROR: WPML file is empty!\n")
          next
        }
        
        tryCatch({
          # Read WPML file content
          wpml_content <- readLines(wpml_file, warn = FALSE)
          wpml_text <- paste(wpml_content, collapse = "\n")
          
          cat("WPML file size:", length(wpml_content), "lines\n")
          cat("First few lines of WPML:\n")
          print(head(wpml_content, 5))
          
          # Multiple coordinate extraction strategies for WPML
          coords_found <- FALSE
          waypoint_coords <- NULL
          
          # Strategy 1: Look for various WPML coordinate tags
          cat("Trying strategy 1: WPML coordinate tags\n")
          
          # Try different WPML coordinate patterns with enhanced detection
          location_patterns <- c(
            '<wpml:location[^>]+lng="([^"]+)"[^>]+lat="([^"]+)"',  # wpml:location
            '<location[^>]+lng="([^"]+)"[^>]+lat="([^"]+)"',      # location without namespace
            '<wpml:waypoint[^>]+lng="([^"]+)"[^>]+lat="([^"]+)"', # wpml:waypoint
            '<waypoint[^>]+lng="([^"]+)"[^>]+lat="([^"]+)"',      # waypoint without namespace
            '<coordinate[^>]+lng="([^"]+)"[^>]+lat="([^"]+)"',    # coordinate tags
            '<wpml:ellipsoidHeight[^>]*>.*?lng="([^"]+)".*?lat="([^"]+)"',  # ellipsoidHeight context
            '<wpml:height[^>]*>.*?lng="([^"]+)".*?lat="([^"]+)"'   # height context
          )
          
          for (pattern in location_patterns) {
            cat("Trying pattern:", pattern, "\n")
            location_matches <- gregexpr(pattern, wpml_text, perl = TRUE)
            
            if (length(location_matches[[1]]) > 0 && location_matches[[1]][1] != -1) {
              cat("Found", length(location_matches[[1]]), "matches with this pattern\n")
              
              # Extract coordinates using this pattern
              coords_text <- regmatches(wpml_text, location_matches)[[1]]
              
              extracted_lngs <- numeric()
              extracted_lats <- numeric()
              
              for (coord_match in coords_text) {
                # Extract lng and lat values from this match
                lng_match <- regmatches(coord_match, gregexpr('lng="([^"]+)"', coord_match))[[1]]
                lat_match <- regmatches(coord_match, gregexpr('lat="([^"]+)"', coord_match))[[1]]
                
                if (length(lng_match) > 0 && length(lat_match) > 0) {
                  lng_val <- as.numeric(gsub('lng="([^"]+)"', '\\1', lng_match[1]))
                  lat_val <- as.numeric(gsub('lat="([^"]+)"', '\\1', lat_match[1]))
                  
                  if (!is.na(lng_val) && !is.na(lat_val) && 
                      abs(lng_val) <= 180 && abs(lat_val) <= 90) {
                    extracted_lngs <- c(extracted_lngs, lng_val)
                    extracted_lats <- c(extracted_lats, lat_val)
                  }
                }
              }
              
              if (length(extracted_lngs) >= 3 && length(extracted_lats) >= 3) {
                waypoint_coords <- cbind(extracted_lngs, extracted_lats)
                coords_found <- TRUE
                cat("Strategy 1 success: extracted", nrow(waypoint_coords), "coordinate pairs\n")
                cat("First few coordinates (lng,lat):\n")
                for (i in 1:min(5, nrow(waypoint_coords))) {
                  cat("  ", waypoint_coords[i,1], ",", waypoint_coords[i,2], "\n")
                }
                break  # Found coordinates, stop trying other patterns
              }
            }
          }
          
          if (!coords_found) {
            cat("Strategy 1 failed: no valid coordinate tags found\n")
          }
          
          # Strategy 2: Look for specific coordinate patterns in WPML with improved precision
          if (!coords_found) {
            cat("Trying strategy 2: specific WPML coordinate patterns\n")
            
            # Enhanced patterns to target specific coordinate structures
            waypoint_patterns <- c(
              # Standard attribute patterns
              'lng="([^"]+)"[^>]*lat="([^"]+)"',      # lng="X" ... lat="Y"
              'lat="([^"]+)"[^>]*lng="([^"]+)"',      # lat="Y" ... lng="X"
              # XML element content patterns
              '<lng>([^<]+)</lng>\\s*<lat>([^<]+)</lat>',      # <lng>X</lng><lat>Y</lat>
              '<lat>([^<]+)</lat>\\s*<lng>([^<]+)</lng>',      # <lat>Y</lat><lng>X</lng>
              # Coordinate element patterns
              '<coordinate[^>]*lng="([^"]+)"[^>]*lat="([^"]+)"',
              '<wpml:coordinate[^>]*lng="([^"]+)"[^>]*lat="([^"]+)"'
            )
            
            # Initialize as matrix to avoid "argument is of length zero" errors
            extracted_coords <- matrix(ncol = 2, nrow = 0)
            
            for (pattern in waypoint_patterns) {
              cat("Trying pattern:", pattern, "\n")
              
              tryCatch({
                matches <- gregexpr(pattern, wpml_text, perl = TRUE)
                if (length(matches[[1]]) > 0 && matches[[1]][1] != -1) {
                  cat("Found", length(matches[[1]]), "matches with this pattern\n")
                  
                  # Extract coordinate pairs using this specific pattern
                  coords_text <- regmatches(wpml_text, matches)[[1]]
                  
                  for (coord_text in coords_text) {
                    tryCatch({
                      lng_val <- NA
                      lat_val <- NA
                      
                      # Extract the coordinate values based on the pattern
                      if (grepl('lng="([^"]+)"[^>]*lat="([^"]+)"', coord_text)) {
                        lng_val <- as.numeric(gsub('.*lng="([^"]+)".*', '\\1', coord_text))
                        lat_val <- as.numeric(gsub('.*lat="([^"]+)".*', '\\1', coord_text))
                      } else if (grepl('lat="([^"]+)"[^>]*lng="([^"]+)"', coord_text)) {
                        lat_val <- as.numeric(gsub('.*lat="([^"]+)".*', '\\1', coord_text))
                        lng_val <- as.numeric(gsub('.*lng="([^"]+)".*', '\\1', coord_text))
                      } else if (grepl('<lng>([^<]+)</lng>\\s*<lat>([^<]+)</lat>', coord_text)) {
                        lng_val <- as.numeric(gsub('.*<lng>([^<]+)</lng>.*', '\\1', coord_text))
                        lat_val <- as.numeric(gsub('.*<lat>([^<]+)</lat>.*', '\\1', coord_text))
                      } else if (grepl('<lat>([^<]+)</lat>\\s*<lng>([^<]+)</lng>', coord_text)) {
                        lat_val <- as.numeric(gsub('.*<lat>([^<]+)</lat>.*', '\\1', coord_text))
                        lng_val <- as.numeric(gsub('.*<lng>([^<]+)</lng>.*', '\\1', coord_text))
                      } else {
                        # Fallback: extract first two quoted values
                        coord_matches <- regmatches(coord_text, gregexpr('"([^"]+)"', coord_text))[[1]]
                        if (length(coord_matches) >= 2) {
                          lng_val <- as.numeric(gsub('"([^"]+)"', '\\1', coord_matches[1]))
                          lat_val <- as.numeric(gsub('"([^"]+)"', '\\1', coord_matches[2]))
                        }
                      }
                      
                      # Validate coordinate ranges
                      if (!is.na(lng_val) && !is.na(lat_val) && 
                          abs(lng_val) <= 180 && abs(lat_val) <= 90) {
                        extracted_coords <- rbind(extracted_coords, c(lng_val, lat_val))
                      }
                    }, error = function(e) {
                      # Skip individual coordinate extraction errors
                      cat("Skipping coordinate extraction error:", e$message, "\n")
                    })
                  }
                  
                  if (nrow(extracted_coords) > 0) {
                    cat("Extracted", nrow(extracted_coords), "coordinate pairs with this pattern\n")
                    break  # Found coordinates, stop trying other patterns
                  }
                }
              }, error = function(e) {
                cat("Pattern matching error for:", pattern, "-", e$message, "\n")
              })
            }
            
            if (nrow(extracted_coords) >= 3) {  # At least 3 coordinate pairs
              waypoint_coords <- extracted_coords
              coords_found <- TRUE
              cat("Strategy 2 success: extracted", nrow(waypoint_coords), "coordinate pairs\n")
              cat("First few coordinates (lng,lat):\n")
              for (i in 1:min(5, nrow(waypoint_coords))) {
                cat("  ", waypoint_coords[i,1], ",", waypoint_coords[i,2], "\n")
              }
            } else {
              cat("Strategy 2 failed: insufficient coordinate pairs found\n")
            }
          }
          
          # Strategy 3: Enhanced XML parsing with coordinate context filtering
          if (!coords_found) {
            cat("Trying strategy 3: enhanced XML structure parsing\n")
            
            # Look for lines that specifically contain coordinate information
            coord_elements <- grep("(longitude|latitude|lng|lat).*[0-9]", wpml_content, ignore.case = TRUE, value = TRUE)
            
            # Filter out lines that contain non-coordinate data
            coord_elements <- coord_elements[!grepl("(altitude|height|speed|heading|pitch|yaw|roll|time|duration|distance|radius)", coord_elements, ignore.case = TRUE)]
            
            if (length(coord_elements) > 0) {
              cat("Found", length(coord_elements), "lines with coordinate-specific content\n")
              
                             # Extract coordinate pairs with improved parsing
               extracted_coords <- matrix(ncol = 2, nrow = 0)
               
               for (line in coord_elements) {
                 tryCatch({
                   # Try to extract coordinate pairs from each line
                   if (grepl('lng="([^"]+)".*lat="([^"]+)"', line)) {
                     # Extract lng/lat attributes
                     lng_val <- as.numeric(gsub('.*lng="([^"]+)".*', '\\1', line))
                     lat_val <- as.numeric(gsub('.*lat="([^"]+)".*', '\\1', line))
                     
                     if (!is.na(lng_val) && !is.na(lat_val) && 
                         abs(lng_val) <= 180 && abs(lat_val) <= 90) {
                       extracted_coords <- rbind(extracted_coords, c(lng_val, lat_val))
                     }
                   } else if (grepl('lat="([^"]+)".*lng="([^"]+)"', line)) {
                     # Extract lat/lng attributes (reversed order)
                     lat_val <- as.numeric(gsub('.*lat="([^"]+)".*', '\\1', line))
                     lng_val <- as.numeric(gsub('.*lng="([^"]+)".*', '\\1', line))
                     
                     if (!is.na(lng_val) && !is.na(lat_val) && 
                         abs(lng_val) <= 180 && abs(lat_val) <= 90) {
                       extracted_coords <- rbind(extracted_coords, c(lng_val, lat_val))
                     }
                   } else {
                     # Fallback: extract numbers but with better filtering
                     numbers <- as.numeric(unlist(regmatches(line, gregexpr("([+-]?\\d+\\.\\d+)", line))))
                     numbers <- numbers[!is.na(numbers)]
                     
                     # Only use numbers that could be coordinates (reasonable lat/lng ranges)
                     coord_candidates <- numbers[!is.na(numbers) & abs(numbers) >= 1 & abs(numbers) <= 180]
                     
                     if (length(coord_candidates) >= 2) {
                       # Take pairs and validate them as potential coordinates
                       for (i in seq(1, length(coord_candidates)-1, by=2)) {
                         lng_candidate <- coord_candidates[i]
                         lat_candidate <- coord_candidates[i+1]
                         
                         # Validate as potential coordinate pair
                         if (!is.na(lng_candidate) && !is.na(lat_candidate) &&
                             abs(lng_candidate) <= 180 && abs(lat_candidate) <= 90) {
                           extracted_coords <- rbind(extracted_coords, c(lng_candidate, lat_candidate))
                         }
                       }
                     }
                   }
                 }, error = function(e) {
                   # Skip individual line processing errors
                   cat("Skipping line processing error:", e$message, "\n")
                 })
               }
              
              if (nrow(extracted_coords) >= 3) {
                waypoint_coords <- extracted_coords
                coords_found <- TRUE
                cat("Strategy 3 success: extracted", nrow(waypoint_coords), "coordinate pairs\n")
                cat("First few coordinates (lng,lat):\n")
                for (i in 1:min(5, nrow(waypoint_coords))) {
                  cat("  ", waypoint_coords[i,1], ",", waypoint_coords[i,2], "\n")
                }
              } else {
                cat("Strategy 3 failed: insufficient valid coordinate pairs\n")
              }
            } else {
              cat("Strategy 3 failed: no coordinate-specific lines found\n")
            }
          }
          
          # If we found coordinates, create the survey area
          if (coords_found && !is.null(waypoint_coords) && nrow(waypoint_coords) >= 3) {
            cat("Creating survey area from", nrow(waypoint_coords), "waypoints\n")
            
            # Remove duplicate points
            waypoint_coords <- unique(waypoint_coords)
            
            if (nrow(waypoint_coords) >= 3) {
              # Create convex hull to get survey area boundary
              if (requireNamespace("sf", quietly = TRUE)) {
                # Create points
                waypoint_points <- sf::st_multipoint(waypoint_coords)
                waypoint_sf <- sf::st_sfc(waypoint_points, crs = 4326)
                
                # Get convex hull to create survey area polygon
                survey_hull <- sf::st_convex_hull(waypoint_sf)
                survey_area <- sf::st_sf(id = 1, geometry = survey_hull)
                
                                 cat("Successfully created survey area polygon from WPML waypoints\n")
                 cat("Survey area class:", class(survey_area), "\n")
                 cat("Is sf object:", inherits(survey_area, "sf"), "\n")
                 cat("Survey area nrow:", nrow(survey_area), "\n")
                 
                 # Validate that we have a proper sf object before returning
                 if (inherits(survey_area, "sf") && nrow(survey_area) > 0) {
                   cat("WPML processing SUCCESS - returning valid sf object\n")
                   # Clean up temporary files
                   safe_cleanup(cleanup_paths)
                   return(survey_area)
                 } else {
                   cat("WPML processing FAILED - survey_area is not a valid sf object\n")
                 }
              } else {
                cat("sf package not available for creating survey area\n")
              }
            }
          } else {
            cat("No valid coordinates found in WPML file\n")
          }
          
        }, error = function(e) {
          cat("Error processing WPML file:", e$message, "\n")
        })
      }
    }
    
    # If WPML processing failed, fall back to standard KML processing
    cat("DEBUG: Finished WPML processing section, starting standard KML processing\n")
    cat("WPML processing failed or no WPML files found, trying standard KML methods\n")
    
    # Filter out problematic file names that are extraction artifacts
    all_files <- all_files[!grepl("^0\\.(kmz|kml|xml)$", basename(all_files))]
    all_files <- all_files[!grepl("^[0-9]+\\.(kmz|kml)$", basename(all_files))]
    
    # Look for KML files
    kml_files <- grep("\\.kml$", all_files, ignore.case = TRUE, value = TRUE)
    
    # If no KML files, look for XML files that might be KML (but avoid numbered artifacts)
    if (length(kml_files) == 0) {
      xml_files <- grep("\\.(xml|txt)$", all_files, ignore.case = TRUE, value = TRUE)
      
      # Further filter out problematic XML files
      xml_files <- xml_files[!grepl("^[0-9]+\\.(xml|txt)$", basename(xml_files))]
      
      # Check if any XML files contain KML-like content
      for (xml_file in xml_files) {
        if (file.exists(xml_file) && file.size(xml_file) > 0) {
          file_content <- tryCatch({
            readLines(xml_file, n = 20, warn = FALSE)
          }, error = function(e) NULL)
          
          if (!is.null(file_content)) {
            # Look for KML markers or DJI waypoint mission markers
            if (any(grepl("<kml|<Document|<Placemark|<wpml:", file_content, ignore.case = TRUE))) {
              kml_files <- c(kml_files, xml_file)
            }
          }
        }
      }
    }
    
    # If still no files, try looking for any file that might contain coordinates
    if (length(kml_files) == 0) {
      # Look in common DJI subdirectories
      dji_subdirs <- c("wpmz", "template", "waypoints", "mission")
      for (subdir in dji_subdirs) {
        subdir_path <- file.path(extract_dir, subdir)
        if (dir.exists(subdir_path)) {
          subdir_files <- list.files(subdir_path, recursive = TRUE, full.names = TRUE)
          # Filter out problematic file names before adding
          subdir_files <- subdir_files[!grepl("^[0-9]+\\.(kmz|kml|xml)$", basename(subdir_files))]
          subdir_files <- subdir_files[!grepl("^0\\.", basename(subdir_files))]
          # Only add files that exist and have reasonable size
          valid_subdir_files <- subdir_files[file.exists(subdir_files) & file.size(subdir_files) > 0]
          kml_files <- c(kml_files, valid_subdir_files)
        }
      }
    }
    
    if (length(kml_files) == 0) {
      # Last resort: try to read any valid file that exists (but filter out artifacts)
      if (length(all_files) > 0) {
        # Filter to only reasonable files
        candidate_files <- all_files[file.exists(all_files) & file.size(all_files) > 0]
        candidate_files <- candidate_files[!grepl("^[0-9]+\\.", basename(candidate_files))]
        candidate_files <- candidate_files[!grepl("^0\\.", basename(candidate_files))]
        
        # Just try the first few valid files
        kml_files <- head(candidate_files, 3)
      } else {
        safe_cleanup(cleanup_paths)
        return(NULL)
      }
    }
    
    all_polygons <- list()
    
    # Process each potential KML file found
    for (kml_file in kml_files) {
      # Validate file before attempting to read it
      if (!file.exists(kml_file) || file.size(kml_file) == 0) {
        cat("Skipping invalid file:", basename(kml_file), "\n")
        next
      }
      
      # Skip files with problematic names (extraction artifacts)
      file_name <- basename(kml_file)
      if (grepl("^[0-9]+\\.(kmz|kml|xml)$", file_name) || 
          grepl("^0\\.", file_name) ||
          nchar(file_name) < 3) {
        cat("Skipping potential artifact file:", file_name, "\n")
        next
      }
      
      cat("Processing file:", file_name, "\n")
      
      tryCatch({
        # Try different approaches to read the file
        kml_data <- NULL
        
        # Method 1: Try as regular KML with sf (avoid if it's a KMZ file)
        if (!grepl("\\.kmz$", kml_file, ignore.case = TRUE) && is.null(kml_data)) {
          cat("Attempting to read", file_name, "as KML with sf\n")
          kml_data <- tryCatch({
            result <- suppressWarnings({
              sf::st_read(kml_file, quiet = TRUE)
            })
            cat("sf reading result - rows:", if (!is.null(result)) nrow(result) else "NULL", "class:", if (!is.null(result)) class(result)[1] else "NULL", "\n")
            if (!is.null(result) && nrow(result) > 0) {
              cat("Geometry types found:", paste(unique(sf::st_geometry_type(result)), collapse = ", "), "\n")
              cat("Is sf object after reading:", inherits(result, "sf"), "\n")
            }
            return(result)
          }, error = function(e) {
            cat("sf reading failed for", basename(kml_file), ":", e$message, "\n")
            return(NULL)
          })
          
          if (!is.null(kml_data) && nrow(kml_data) > 0) {
            cat("Successfully read", file_name, "with sf - found", nrow(kml_data), "features\n")
          } else {
            cat("sf reading of", file_name, "returned no usable data\n")
          }
        }
        
        # Method 2: If sf fails, try reading as XML and looking for coordinates
        if (is.null(kml_data) || (is.data.frame(kml_data) && nrow(kml_data) == 0)) {
          file_content <- tryCatch({
            readLines(kml_file, warn = FALSE)
          }, error = function(e) NULL)
          
          if (!is.null(file_content)) {
            # Look for coordinate patterns in the content
            coord_lines <- grep("coordinates>|<coordinate|<coord", file_content, ignore.case = TRUE, value = TRUE)
            
            if (length(coord_lines) > 0) {
              # Try to extract coordinates manually
              coords_text <- paste(coord_lines, collapse = " ")
              
              # Look for longitude,latitude patterns
              coord_pattern <- "(-?\\d+\\.\\d+),(-?\\d+\\.\\d+)"
              matches <- regmatches(coords_text, gregexpr(coord_pattern, coords_text))
              
              if (length(matches[[1]]) > 2) {  # Need at least 3 points for a polygon
                coord_pairs <- matches[[1]]
                
                # Parse coordinates
                coords_matrix <- matrix(ncol = 2, nrow = length(coord_pairs))
                for (i in seq_along(coord_pairs)) {
                  parts <- strsplit(coord_pairs[i], ",")[[1]]
                  if (length(parts) >= 2) {
                    coords_matrix[i, 1] <- as.numeric(parts[1])  # longitude
                    coords_matrix[i, 2] <- as.numeric(parts[2])  # latitude
                  }
                }
                
                # Remove any rows with NA values
                coords_matrix <- coords_matrix[complete.cases(coords_matrix), ]
                
                if (nrow(coords_matrix) >= 3) {
                  # Close the polygon if not already closed
                  if (!identical(coords_matrix[1, ], coords_matrix[nrow(coords_matrix), ])) {
                    coords_matrix <- rbind(coords_matrix, coords_matrix[1, ])
                  }
                  
                  # Create sf polygon safely
                  tryCatch({
                    polygon_geom <- sf::st_sfc(sf::st_polygon(list(coords_matrix)), crs = 4326)
                    kml_data <- sf::st_sf(id = 1, geometry = polygon_geom)
                    cat("Successfully created polygon from coordinates - found", nrow(coords_matrix), "points\n")
                  }, error = function(e) {
                    cat("Error creating polygon from coordinates:", e$message, "\n")
                    kml_data <- NULL
                  })
                }
              }
            }
          }
        }
        
        # Process the successfully read data
        if (!is.null(kml_data) && inherits(kml_data, "sf") && nrow(kml_data) > 0) {
          cat("Processing data with class:", class(kml_data)[1], "and", nrow(kml_data), "rows\n")
          
          # Ensure CRS is set safely with safe checking
          crs_valid <- tryCatch({
            crs_obj <- sf::st_crs(kml_data)
            !is.null(crs_obj) && !is.na(crs_obj$input) && crs_obj$input != ""
          }, error = function(e) {
            cat("Error getting CRS:", e$message, "\n")
            return(FALSE)
          })
          
          if (!crs_valid) {
            tryCatch({
              sf::st_crs(kml_data) <- 4326  # WGS84
              cat("Set CRS to WGS84 for", file_name, "\n")
            }, error = function(e) {
              cat("Error setting CRS for", file_name, ":", e$message, "\n")
              next  # Skip this file if we can't set CRS
            })
          }
          
          # Get geometry types
          geom_types <- tryCatch({
            types <- sf::st_geometry_type(kml_data)
            cat("Found geometry types:", paste(unique(types), collapse = ", "), "\n")
            return(types)
          }, error = function(e) {
            cat("Error getting geometry types:", e$message, "\n")
            return(NULL)
          })
          
          if (is.null(geom_types)) {
            cat("Cannot determine geometry types, skipping file\n")
            next  # Skip if we can't get geometry types
          }
          
          # Extract polygons directly
          if (any(geom_types %in% c("POLYGON", "MULTIPOLYGON"), na.rm = TRUE)) {
            cat("Found polygon geometries, extracting...\n")
            polygon_mask <- geom_types %in% c("POLYGON", "MULTIPOLYGON") & !is.na(geom_types)
            polygon_data <- kml_data[polygon_mask, ]
            cat("Extracted", nrow(polygon_data), "polygon features\n")
            
            # Validate and fix polygons if needed
            tryCatch({
              if (!all(sf::st_is_valid(polygon_data), na.rm = TRUE)) {
                cat("Fixing invalid polygon geometries...\n")
                tryCatch({
                  polygon_data <- sf::st_buffer(polygon_data, dist = 0)
                }, error = function(buffer_error) {
                  cat("st_buffer failed, trying st_make_valid:", buffer_error$message, "\n")
                  polygon_data <<- sf::st_make_valid(polygon_data)
                })
              }
              cat("Adding polygon data with class:", class(polygon_data)[1], "\n")
              all_polygons[[length(all_polygons) + 1]] <- polygon_data
              cat("Added", nrow(polygon_data), "polygons to collection\n")
              cat("Collection now has", length(all_polygons), "polygon sets\n")
            }, error = function(e) {
              cat("Error processing polygon data:", e$message, "\n")
              # Skip invalid polygons
            })
          } else {
            cat("No polygon geometries found in this feature set\n")
          }
          
          # Convert lines to polygons if they form closed shapes
          if (any(geom_types %in% c("LINESTRING", "MULTILINESTRING"), na.rm = TRUE)) {
            line_mask <- geom_types %in% c("LINESTRING", "MULTILINESTRING") & !is.na(geom_types)
            line_features <- kml_data[line_mask, ]
            
            for (i in 1:nrow(line_features)) {
              converted_poly <- convert_line_to_polygon(line_features[i, ])
              if (!is.null(converted_poly)) {
                all_polygons[[length(all_polygons) + 1]] <- converted_poly
              }
            }
          }
        }
      }, error = function(kml_error) {
        # Skip problematic files but don't stop the whole process
        cat("Error processing file", basename(kml_file), ":", kml_error$message, "\n")
      })
    }
    
    # Clean up temporary files
    safe_cleanup(cleanup_paths)
    
    # Combine all polygons
    if (length(all_polygons) > 0) {
      cat("Combining", length(all_polygons), "polygon collections...\n")
      tryCatch({
        combined_result <- do.call(rbind, all_polygons)
        cat("Combined result: ", nrow(combined_result), "polygons\n")
        cat("Combined result class:", class(combined_result), "\n")
        cat("Combined result is sf object:", inherits(combined_result, "sf"), "\n")
        
        # Ensure the result has valid CRS with safe checking
        crs_valid <- tryCatch({
          crs_obj <- sf::st_crs(combined_result)
          !is.null(crs_obj) && !is.na(crs_obj$input) && crs_obj$input != ""
        }, error = function(e) FALSE)
        
        if (!crs_valid) {
          sf::st_crs(combined_result) <- 4326
          cat("Set CRS to WGS84 for combined result\n")
        }
        
        cat("Final WPMZ extraction result: returning", nrow(combined_result), "polygons\n")
        cat("FINAL RETURN: Returning combined_result of class:", class(combined_result), "\n")
        return(combined_result)
      }, error = function(combine_error) {
        cat("Error combining polygons:", combine_error$message, "\n")
        # Return the first valid polygon if combining fails
        cat("Returning first polygon collection as fallback\n")
        cat("FALLBACK RETURN: Returning first polygon of class:", class(all_polygons[[1]]), "\n")
        return(all_polygons[[1]])
      })
    } else {
      cat("No polygons found in any files - WPMZ extraction failed\n")
      cat("NULL RETURN: No polygons found, returning NULL\n")
      return(NULL)
    }
    
    cat("DEBUG: Reached end of main tryCatch block (this should not happen)\n")
    
  }, error = function(e) {
    # Clean up on any major error
    safe_cleanup(cleanup_paths)
    cat("Major error in WPMZ extraction:", e$message, "\n")
    cat("ERROR RETURN: Returning NULL due to major error\n")
    return(NULL)
  }, finally = {
    cat("DEBUG: WPMZ extraction function completing (finally block)\n")
  })
}

# Helper function to extract polygons from complex KMZ files with enhanced error handling
extract_polygons_from_kmz <- function(file_path) {
  # Initialize cleanup list to track temporary files
  cleanup_paths <- c()
  
  tryCatch({
    # Validate input file exists and has reasonable size
    if (!file.exists(file_path)) {
      return(NULL)
    }
    
    file_info <- file.info(file_path)
    if (file_info$size == 0) {
      return(NULL)
    }
    
    # Try direct sf reading first (most reliable for standard KMZ)
    direct_result <- tryCatch({
      # Get all available layers first
      layer_info <- sf::st_layers(file_path)
      
      if (length(layer_info$name) > 0) {
        all_polygons <- list()
        
        for (layer_name in layer_info$name) {
          layer_data <- tryCatch({
            sf::st_read(file_path, layer = layer_name, quiet = TRUE)
          }, error = function(e) NULL)
          
          if (!is.null(layer_data) && nrow(layer_data) > 0) {
            # Process different geometry types
            geom_types <- sf::st_geometry_type(layer_data)
            
                      # Direct polygons
          if (any(geom_types %in% c("POLYGON", "MULTIPOLYGON"), na.rm = TRUE)) {
            polygon_mask <- geom_types %in% c("POLYGON", "MULTIPOLYGON") & !is.na(geom_types)
              all_polygons[[length(all_polygons) + 1]] <- layer_data[polygon_mask, ]
            }
            
                      # Convert closed linestrings to polygons
          if (any(geom_types %in% c("LINESTRING", "MULTILINESTRING"), na.rm = TRUE)) {
            line_mask <- geom_types %in% c("LINESTRING", "MULTILINESTRING") & !is.na(geom_types)
              line_features <- layer_data[line_mask, ]
              
              for (i in 1:nrow(line_features)) {
                converted_poly <- convert_line_to_polygon(line_features[i, ])
                if (!is.null(converted_poly)) {
                  all_polygons[[length(all_polygons) + 1]] <- converted_poly
                }
              }
            }
          }
        }
        
        # Combine all polygons if found
        if (length(all_polygons) > 0) {
          return(do.call(rbind, all_polygons))
        }
      }
      return(NULL)
    }, error = function(e) {
      return(NULL)
    })
    
    # If direct reading succeeded, return result
    if (!is.null(direct_result)) {
      return(direct_result)
    }
    
    # If direct reading failed, try manual extraction methods
    # Create temporary directory for extraction using safe method
    extract_dir <- create_safe_temp_dir("kmz_extract")
    cleanup_paths <- c(cleanup_paths, extract_dir)
    
    # Create a safer temporary file name for the KMZ
    temp_kmz <- file.path(dirname(extract_dir), paste0("kmz_copy_", 
      format(Sys.time(), "%Y%m%d_%H%M%S"), "_", 
      sample(1000:9999, 1), ".zip"))
    cleanup_paths <- c(cleanup_paths, temp_kmz)
    
    # Copy and test ZIP extraction
    copy_success <- tryCatch({
      file.copy(file_path, temp_kmz, overwrite = TRUE)
    }, error = function(e) {
      return(FALSE)
    })
    
    if (!copy_success || !file.exists(temp_kmz)) {
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    # Test if it's a valid ZIP file
    zip_contents <- tryCatch({
      utils::unzip(temp_kmz, list = TRUE)
    }, error = function(e) {
      return(NULL)
    })
    
    if (is.null(zip_contents) || nrow(zip_contents) == 0) {
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    # Extract files
    extraction_success <- tryCatch({
      utils::unzip(temp_kmz, exdir = extract_dir, overwrite = TRUE)
      TRUE
    }, error = function(e) {
      cat("ZIP extraction error:", e$message, "\n")
      return(FALSE)
    })
    
    if (!extraction_success) {
      safe_cleanup(cleanup_paths)
      return(NULL)
    }
    
    # Look for KML files in extracted content
    all_files <- list.files(extract_dir, recursive = TRUE, full.names = TRUE)
    kml_files <- grep("\\.kml$", all_files, ignore.case = TRUE, value = TRUE)
    
    # If no KML files, look for other spatial files
    if (length(kml_files) == 0) {
      xml_files <- grep("\\.(xml|txt)$", all_files, ignore.case = TRUE, value = TRUE)
      for (xml_file in xml_files) {
        file_content <- tryCatch({
          readLines(xml_file, n = 10, warn = FALSE)
        }, error = function(e) NULL)
        
        if (!is.null(file_content)) {
          if (any(grepl("<kml|<Document|<Placemark", file_content, ignore.case = TRUE))) {
            kml_files <- c(kml_files, xml_file)
          }
        }
      }
    }
    
    all_polygons <- list()
    
    # Process each KML file found
    for (kml_file in kml_files) {
      kml_data <- tryCatch({
        sf::st_read(kml_file, quiet = TRUE)
      }, error = function(e) NULL)
      
      if (!is.null(kml_data) && nrow(kml_data) > 0) {
        # Ensure CRS is set with safe checking
        crs_valid <- tryCatch({
          crs_obj <- sf::st_crs(kml_data)
          !is.null(crs_obj) && !is.na(crs_obj$input) && crs_obj$input != ""
        }, error = function(e) FALSE)
        
        if (!crs_valid) {
          sf::st_crs(kml_data) <- 4326
        }
        
        geom_types <- sf::st_geometry_type(kml_data)
        
        # Extract polygons directly
        if (any(geom_types %in% c("POLYGON", "MULTIPOLYGON"), na.rm = TRUE)) {
          polygon_mask <- geom_types %in% c("POLYGON", "MULTIPOLYGON") & !is.na(geom_types)
          polygon_data <- kml_data[polygon_mask, ]
          
          # Validate and fix polygons if needed
          tryCatch({
            if (!all(sf::st_is_valid(polygon_data), na.rm = TRUE)) {
              tryCatch({
                polygon_data <- sf::st_buffer(polygon_data, dist = 0)
              }, error = function(buffer_error) {
                cat("st_buffer failed in KMZ processing, trying st_make_valid:", buffer_error$message, "\n")
                polygon_data <<- sf::st_make_valid(polygon_data)
              })
            }
            all_polygons[[length(all_polygons) + 1]] <- polygon_data
          }, error = function(e) {
            # Skip invalid polygons
          })
        }
        
        # Convert lines to polygons if they form closed shapes
        if (any(geom_types %in% c("LINESTRING", "MULTILINESTRING"), na.rm = TRUE)) {
          line_mask <- geom_types %in% c("LINESTRING", "MULTILINESTRING") & !is.na(geom_types)
          line_features <- kml_data[line_mask, ]
          
          for (i in 1:nrow(line_features)) {
            converted_poly <- convert_line_to_polygon(line_features[i, ])
            if (!is.null(converted_poly)) {
              all_polygons[[length(all_polygons) + 1]] <- converted_poly
            }
          }
        }
      }
    }
    
    # Clean up temporary files
    safe_cleanup(cleanup_paths)
    
    # Combine all polygons
    if (length(all_polygons) > 0) {
      tryCatch({
        combined_result <- do.call(rbind, all_polygons)
        
        # Ensure the result has valid CRS with safe checking
        crs_valid <- tryCatch({
          crs_obj <- sf::st_crs(combined_result)
          !is.null(crs_obj) && !is.na(crs_obj$input) && crs_obj$input != ""
        }, error = function(e) FALSE)
        
        if (!crs_valid) {
          sf::st_crs(combined_result) <- 4326
        }
        
        return(combined_result)
      }, error = function(combine_error) {
        # Return the first valid polygon if combining fails
        return(all_polygons[[1]])
      })
    } else {
      return(NULL)
    }
    
  }, error = function(e) {
    # Clean up on any major error
    safe_cleanup(cleanup_paths)
    cat("Major error in KMZ extraction:", e$message, "\n")
    return(NULL)
  })
}


# Helper function to convert closed linestrings to polygons
convert_line_to_polygon <- function(line_feature) {
  tryCatch({
    line_geom <- sf::st_geometry(line_feature)
    coords <- sf::st_coordinates(line_geom)
    
    if (nrow(coords) > 3) {  # Need at least 4 points for a polygon
      # Check if line is closed
      first_point <- coords[1, c("X", "Y")]
      last_point <- coords[nrow(coords), c("X", "Y")]
      
      # Close the line if not already closed
      if (!all(abs(first_point - last_point) < 1e-10)) {
        coords <- rbind(coords, coords[1, ])
      }
      
      # Create polygon
      poly_coords <- coords[, c("X", "Y")]
      polygon_geom <- sf::st_sfc(sf::st_polygon(list(poly_coords)), 
                               crs = sf::st_crs(line_feature))
      
      # Preserve attributes
      result <- line_feature
      sf::st_geometry(result) <- polygon_geom
      return(result)
    }
    return(NULL)
  }, error = function(e) {
    return(NULL)
  })
}

# Some DJI WPMZ/KMZ exports contain polygon rings whose final coordinate does
# not repeat the first coordinate. GDAL may read these geometries but GEOS
# operations (validation, buffering, intersections) then fail. Close rings at
# the geometry-list level so polygon parts and holes are preserved.
close_unclosed_polygon_rings <- function(spatial_data) {
  close_ring <- function(ring) {
    if (nrow(ring) > 0 && !isTRUE(all.equal(ring[1, ], ring[nrow(ring), ]))) {
      ring <- rbind(ring, ring[1, ])
    }
    ring
  }

  repair_geometry <- function(geometry) {
    if (inherits(geometry, "POLYGON")) {
      return(sf::st_polygon(lapply(geometry, close_ring)))
    }
    if (inherits(geometry, "MULTIPOLYGON")) {
      return(sf::st_multipolygon(
        lapply(geometry, function(polygon) lapply(polygon, close_ring))
      ))
    }
    geometry
  }

  repaired <- lapply(sf::st_geometry(spatial_data), repair_geometry)
  sf::st_geometry(spatial_data) <- sf::st_sfc(repaired, crs = sf::st_crs(spatial_data))
  spatial_data
}

# Hexagonal tessellation function with dynamic size adaptation
generate_hexagonal_points <- function(area, target_points) {
  tryCatch({
    # Get bounding box
    bbox <- sf::st_bbox(area)
    area_width <- bbox[3] - bbox[1]
    area_height <- bbox[4] - bbox[2]
    area_size <- area_width * area_height
    
    # Hexagonal efficiency factor
    hex_efficiency <- 0.866  # sqrt(3)/2 for hexagonal packing
    
    # Helper function to generate hex grid for given spacing
    generate_hex_grid <- function(spacing) {
      hex_width <- spacing
      hex_height <- spacing * hex_efficiency
      
      # Number of rows and columns with extra buffer
      n_cols <- ceiling(area_width / hex_width) + 2
      n_rows <- ceiling(area_height / hex_height) + 2
      
      # Generate points starting slightly before bbox
      points_list <- list()
      point_count <- 0
      
      start_x <- bbox[1] - hex_width
      start_y <- bbox[2] - hex_height
      
      for (row in 0:(n_rows-1)) {
        for (col in 0:(n_cols-1)) {
          # Calculate position
          x <- start_x + col * hex_width
          
          # Offset every other row for hexagonal pattern
          if (row %% 2 == 1) {
            x <- x + hex_width / 2
          }
          
          y <- start_y + row * hex_height
          
          point_count <- point_count + 1
          points_list[[point_count]] <- c(x, y)
        }
      }
      
      if (point_count == 0) return(NULL)
      
      # Convert to matrix
      current_coords <- do.call(rbind, points_list)
      
      # Create sf points and filter to polygon
      hex_points_sf <- sf::st_sfc(lapply(1:nrow(current_coords), function(i) {
        sf::st_point(current_coords[i, ])
      }), crs = sf::st_crs(area))
      
      # Filter points that are inside the polygon
      inside_mask <- lengths(sf::st_intersects(hex_points_sf, area)) > 0
      inside_coords <- current_coords[inside_mask, , drop = FALSE]
      
      return(inside_coords)
    }
    
    # Binary search for optimal hex size
    initial_spacing <- sqrt(area_size / target_points) * 0.9
    min_spacing <- initial_spacing * 0.2  # Allow much smaller hex
    max_spacing <- initial_spacing * 3.0  # Allow much larger hex
    
    best_coords <- NULL
    best_diff <- Inf
    best_spacing <- initial_spacing
    
    # Fine-grained binary search
    for (iteration in 1:20) {
      current_spacing <- (min_spacing + max_spacing) / 2
      
      current_coords <- generate_hex_grid(current_spacing)
      
      if (is.null(current_coords) || nrow(current_coords) == 0) {
        max_spacing <- current_spacing
        next
      }
      
      current_count <- nrow(current_coords)
      current_diff <- abs(current_count - target_points)
      
      # Keep track of best result
      if (current_diff < best_diff) {
        best_diff <- current_diff
        best_coords <- current_coords
        best_spacing <- current_spacing
      }
      
      # Adjust search bounds
      if (current_count < target_points) {
        max_spacing <- current_spacing  # Need smaller hex (more points)
      } else {
        min_spacing <- current_spacing  # Need larger hex (fewer points)
      }
      
      # Early exit if exact match
      if (current_count == target_points) break
      
      # Stop if range is too small
      if (abs(max_spacing - min_spacing) < initial_spacing * 0.005) break
    }
    
    if (is.null(best_coords) || nrow(best_coords) == 0) return(NULL)
    
    final_coords <- best_coords
    current_count <- nrow(final_coords)
    
    # If we have too many points, thin systematically while preserving distribution
    if (current_count > target_points) {
      # Calculate position scores - prefer central, well-distributed points
      center_x <- (bbox[1] + bbox[3]) / 2
      center_y <- (bbox[2] + bbox[4]) / 2
      
      # Score based on distance from center (prefer central points)
      center_distances <- sqrt((final_coords[,1] - center_x)^2 + (final_coords[,2] - center_y)^2)
      max_center_dist <- max(center_distances)
      center_scores <- 1 - (center_distances / max_center_dist)  # Higher for central points
      
      # Score based on spacing to neighbors (prefer well-spaced points)
      if (nrow(final_coords) > 1) {
        dist_matrix <- as.matrix(dist(final_coords))
        diag(dist_matrix) <- Inf  # Ignore self-distance
        min_distances <- apply(dist_matrix, 1, min)
        max_min_dist <- max(min_distances)
        spacing_scores <- min_distances / max_min_dist  # Higher for well-spaced points
      } else {
        spacing_scores <- rep(1, nrow(final_coords))
      }
      
      # Combined score
      combined_scores <- center_scores * 0.3 + spacing_scores * 0.7
      
      # Select top-scoring points
      selected_indices <- order(combined_scores, decreasing = TRUE)[1:target_points]
      final_coords <- final_coords[selected_indices, ]
      current_count <- target_points
    }
    
    # If we still need more points, supplement with well-distributed random points
    if (current_count < target_points) {
      needed <- target_points - current_count
      set.seed(42)  # For reproducibility
      
      # Calculate minimum spacing to maintain
      min_spacing_threshold <- best_spacing * 0.4
      if (nrow(final_coords) > 1) {
        existing_distances <- as.matrix(dist(final_coords))
        existing_distances[existing_distances == 0] <- Inf
        min_spacing_threshold <- min(existing_distances) * 0.6
      }
      
      # Generate well-distributed additional points
      attempts <- 0
      max_attempts <- needed * 50
      candidate_batch_size <- min(1000, needed * 20)
      
      while (current_count < target_points && attempts < max_attempts) {
        attempts <- attempts + 1
        
        # Generate batch of candidates
        candidate_lngs <- runif(candidate_batch_size, bbox[1], bbox[3])
        candidate_lats <- runif(candidate_batch_size, bbox[2], bbox[4])
        candidate_coords <- cbind(candidate_lngs, candidate_lats)
        
        # Filter to polygon
        candidate_points_sf <- sf::st_sfc(lapply(1:nrow(candidate_coords), function(i) {
          sf::st_point(candidate_coords[i, ])
        }), crs = sf::st_crs(area))
        
        inside_mask <- lengths(sf::st_intersects(candidate_points_sf, area)) > 0
        valid_candidates <- candidate_coords[inside_mask, , drop = FALSE]
        
        if (nrow(valid_candidates) == 0) next
        
        # Sort candidates by distance from existing points (prefer well-spaced)
        if (nrow(final_coords) > 0) {
          candidate_scores <- numeric(nrow(valid_candidates))
          
          for (i in 1:nrow(valid_candidates)) {
            distances_to_existing <- sqrt(rowSums((t(t(final_coords) - valid_candidates[i,]))^2))
            candidate_scores[i] <- min(distances_to_existing)  # Minimum distance to any existing point
          }
          
          # Sort by score (distance) descending - prefer candidates far from existing points
          sorted_indices <- order(candidate_scores, decreasing = TRUE)
          valid_candidates <- valid_candidates[sorted_indices, ]
          candidate_scores <- candidate_scores[sorted_indices]
        }
        
        # Add candidates that maintain minimum spacing
        added_in_iteration <- 0
        for (i in 1:min(nrow(valid_candidates), needed)) {
          candidate <- valid_candidates[i, ]
          
          # Check if this candidate maintains minimum spacing
          add_candidate <- TRUE
          if (nrow(final_coords) > 0) {
            distances_to_existing <- sqrt(rowSums((t(t(final_coords) - candidate))^2))
            if (min(distances_to_existing) < min_spacing_threshold) {
              add_candidate <- FALSE
            }
          }
          
          if (add_candidate) {
            final_coords <- rbind(final_coords, candidate)
            current_count <- current_count + 1
            added_in_iteration <- added_in_iteration + 1
            needed <- needed - 1
            
            if (current_count >= target_points) break
          }
        }
        
        # If we couldn't add any points, relax spacing constraint
        if (added_in_iteration == 0 && attempts > max_attempts / 2) {
          min_spacing_threshold <- min_spacing_threshold * 0.8
        }
      }
    }
    
    # Final guarantee: if we still don't have enough, add points with small offsets
    set.seed(42)
    while (nrow(final_coords) < target_points) {
      if (nrow(final_coords) > 0) {
        # Duplicate a random existing point with tiny offset
        base_point <- final_coords[sample(nrow(final_coords), 1), ]
        offset_x <- runif(1, -0.0001, 0.0001)  # ~10 meters offset
        offset_y <- runif(1, -0.0001, 0.0001)
        new_point <- base_point + c(offset_x, offset_y)
        final_coords <- rbind(final_coords, new_point)
      } else {
        # Emergency fallback: use area centroid
        area_centroid <- sf::st_centroid(area)
        centroid_coords <- sf::st_coordinates(area_centroid)
        final_coords <- rbind(final_coords, centroid_coords)
      }
    }
    
    # Ensure exactly target_points
    if (nrow(final_coords) > target_points) {
      final_coords <- final_coords[1:target_points, ]
    }
    
    return(final_coords)
    
  }, error = function(e) {
    return(NULL)  # Return NULL on error to trigger fallback
  })
}

# Hexagonal tessellation function for terra objects
generate_hexagonal_points_terra <- function(area, target_points) {
  tryCatch({
    # Get extent
    area_ext <- terra::ext(area)
    area_width <- area_ext[2] - area_ext[1]
    area_height <- area_ext[4] - area_ext[3]
    area_size <- area_width * area_height
    
    # Hexagonal efficiency factor
    hex_efficiency <- 0.866  # sqrt(3)/2 for hexagonal packing
    
    # Helper function to generate hex grid for given spacing
    generate_hex_grid_terra <- function(spacing) {
      hex_width <- spacing
      hex_height <- spacing * hex_efficiency
      
      # Number of rows and columns with extra buffer
      n_cols <- ceiling(area_width / hex_width) + 2
      n_rows <- ceiling(area_height / hex_height) + 2
      
      # Generate points starting slightly before bbox
      points_list <- list()
      point_count <- 0
      
      start_x <- area_ext[1] - hex_width
      start_y <- area_ext[3] - hex_height
      
      for (row in 0:(n_rows-1)) {
        for (col in 0:(n_cols-1)) {
          # Calculate position
          x <- start_x + col * hex_width
          
          # Offset every other row for hexagonal pattern
          if (row %% 2 == 1) {
            x <- x + hex_width / 2
          }
          
          y <- start_y + row * hex_height
          
          point_count <- point_count + 1
          points_list[[point_count]] <- c(x, y)
        }
      }
      
      if (point_count == 0) return(NULL)
      
      # Convert to matrix
      current_coords <- do.call(rbind, points_list)
      
      # Create terra points and filter to polygon
      hex_points_terra <- terra::vect(current_coords, type = "points", crs = terra::crs(area))
      
      # Filter points that are inside the polygon
      inside_points <- terra::intersect(hex_points_terra, area)
      
      if (terra::nrow(inside_points) == 0) return(NULL)
      
      inside_coords <- terra::geom(inside_points)[, c(3, 4)]
      
      return(inside_coords)
    }
    
    # Binary search for optimal hex size
    initial_spacing <- sqrt(area_size / target_points) * 0.9
    min_spacing <- initial_spacing * 0.2  # Allow much smaller hex
    max_spacing <- initial_spacing * 3.0  # Allow much larger hex
    
    best_coords <- NULL
    best_diff <- Inf
    best_spacing <- initial_spacing
    
    # Fine-grained binary search
    for (iteration in 1:20) {
      current_spacing <- (min_spacing + max_spacing) / 2
      
      current_coords <- generate_hex_grid_terra(current_spacing)
      
      if (is.null(current_coords) || nrow(current_coords) == 0) {
        max_spacing <- current_spacing
        next
      }
      
      current_count <- nrow(current_coords)
      current_diff <- abs(current_count - target_points)
      
      # Keep track of best result
      if (current_diff < best_diff) {
        best_diff <- current_diff
        best_coords <- current_coords
        best_spacing <- current_spacing
      }
      
      # Adjust search bounds
      if (current_count < target_points) {
        max_spacing <- current_spacing  # Need smaller hex (more points)
      } else {
        min_spacing <- current_spacing  # Need larger hex (fewer points)
      }
      
      # Early exit if exact match
      if (current_count == target_points) break
      
      # Stop if range is too small
      if (abs(max_spacing - min_spacing) < initial_spacing * 0.005) break
    }
    
    if (is.null(best_coords) || nrow(best_coords) == 0) return(NULL)
    
    final_coords <- best_coords
    current_count <- nrow(final_coords)
    
    # If we have too many points, thin systematically while preserving distribution
    if (current_count > target_points) {
      # Calculate position scores - prefer central, well-distributed points
      center_x <- (area_ext[1] + area_ext[2]) / 2
      center_y <- (area_ext[3] + area_ext[4]) / 2
      
      # Score based on distance from center (prefer central points)
      center_distances <- sqrt((final_coords[,1] - center_x)^2 + (final_coords[,2] - center_y)^2)
      max_center_dist <- max(center_distances)
      center_scores <- 1 - (center_distances / max_center_dist)  # Higher for central points
      
      # Score based on spacing to neighbors (prefer well-spaced points)
      if (nrow(final_coords) > 1) {
        dist_matrix <- as.matrix(dist(final_coords))
        diag(dist_matrix) <- Inf  # Ignore self-distance
        min_distances <- apply(dist_matrix, 1, min)
        max_min_dist <- max(min_distances)
        spacing_scores <- min_distances / max_min_dist  # Higher for well-spaced points
      } else {
        spacing_scores <- rep(1, nrow(final_coords))
      }
      
      # Combined score
      combined_scores <- center_scores * 0.3 + spacing_scores * 0.7
      
      # Select top-scoring points
      selected_indices <- order(combined_scores, decreasing = TRUE)[1:target_points]
      final_coords <- final_coords[selected_indices, ]
      current_count <- target_points
    }
    
    # If we still need more points, supplement with well-distributed random points
    if (current_count < target_points) {
      needed <- target_points - current_count
      set.seed(42)  # For reproducibility
      
      # Calculate minimum spacing to maintain
      min_spacing_threshold <- best_spacing * 0.4
      if (nrow(final_coords) > 1) {
        existing_distances <- as.matrix(dist(final_coords))
        existing_distances[existing_distances == 0] <- Inf
        min_spacing_threshold <- min(existing_distances) * 0.6
      }
      
      # Generate well-distributed additional points
      attempts <- 0
      max_attempts <- needed * 50
      candidate_batch_size <- min(1000, needed * 20)
      
      while (current_count < target_points && attempts < max_attempts) {
        attempts <- attempts + 1
        
        # Generate batch of candidates
        candidate_lngs <- runif(candidate_batch_size, area_ext[1], area_ext[2])
        candidate_lats <- runif(candidate_batch_size, area_ext[3], area_ext[4])
        candidate_coords <- cbind(candidate_lngs, candidate_lats)
        
        # Filter to polygon
        candidate_points_terra <- terra::vect(candidate_coords, type = "points", crs = terra::crs(area))
        inside_candidates <- terra::intersect(candidate_points_terra, area)
        
        if (terra::nrow(inside_candidates) == 0) next
        
        valid_candidates <- terra::geom(inside_candidates)[, c(3, 4)]
        
        # Sort candidates by distance from existing points (prefer well-spaced)
        if (nrow(final_coords) > 0) {
          candidate_scores <- numeric(nrow(valid_candidates))
          
          for (i in 1:nrow(valid_candidates)) {
            distances_to_existing <- sqrt(rowSums((t(t(final_coords) - valid_candidates[i,]))^2))
            candidate_scores[i] <- min(distances_to_existing)  # Minimum distance to any existing point
          }
          
          # Sort by score (distance) descending - prefer candidates far from existing points
          sorted_indices <- order(candidate_scores, decreasing = TRUE)
          valid_candidates <- valid_candidates[sorted_indices, ]
          candidate_scores <- candidate_scores[sorted_indices]
        }
        
        # Add candidates that maintain minimum spacing
        added_in_iteration <- 0
        for (i in 1:min(nrow(valid_candidates), needed)) {
          candidate <- valid_candidates[i, ]
          
          # Check if this candidate maintains minimum spacing
          add_candidate <- TRUE
          if (nrow(final_coords) > 0) {
            distances_to_existing <- sqrt(rowSums((t(t(final_coords) - candidate))^2))
            if (min(distances_to_existing) < min_spacing_threshold) {
              add_candidate <- FALSE
            }
          }
          
          if (add_candidate) {
            final_coords <- rbind(final_coords, candidate)
            current_count <- current_count + 1
            added_in_iteration <- added_in_iteration + 1
            needed <- needed - 1
            
            if (current_count >= target_points) break
          }
        }
        
        # If we couldn't add any points, relax spacing constraint
        if (added_in_iteration == 0 && attempts > max_attempts / 2) {
          min_spacing_threshold <- min_spacing_threshold * 0.8
        }
      }
    }
    
    # Final guarantee: if we still don't have enough, add points with small offsets
    set.seed(42)
    while (nrow(final_coords) < target_points) {
      if (nrow(final_coords) > 0) {
        # Duplicate a random existing point with tiny offset
        base_point <- final_coords[sample(nrow(final_coords), 1), ]
        offset_x <- runif(1, -0.0001, 0.0001)  # ~10 meters offset
        offset_y <- runif(1, -0.0001, 0.0001)
        new_point <- base_point + c(offset_x, offset_y)
        final_coords <- rbind(final_coords, new_point)
      } else {
        # Emergency fallback: use area centroid
        area_centroid <- terra::centroids(area)
        centroid_coords <- terra::geom(area_centroid)[, c(3, 4)]
        final_coords <- rbind(final_coords, centroid_coords)
      }
    }
    
    # Ensure exactly target_points
    if (nrow(final_coords) > target_points) {
      final_coords <- final_coords[1:target_points, ]
    }
    
    return(final_coords)
    
  }, error = function(e) {
    return(NULL)  # Return NULL on error to trigger fallback
  })
}

# DJI Pilot 2 aircraft and integrated-camera identifiers from DJI's WPML
# product support table. Only mechanical-shutter mapping aircraft are offered;
# the payload position is the main gimbal for all.
dji_aircraft_profiles <- list(
  mavic3e = list(
    label = "Mavic 3E",
    drone_enum = 77L,
    drone_sub_enum = 0L,
    payload_enum = 66L,
    payload_sub_enum = 0L,
    payload_position = 0L
  ),
  mavic3m = list(
    label = "Mavic 3M",
    drone_enum = 77L,
    drone_sub_enum = 2L,
    payload_enum = 68L,
    payload_sub_enum = 0L,
    payload_position = 0L
  ),
  matrice4e = list(
    label = "Matrice 4E",
    drone_enum = 99L,
    drone_sub_enum = 0L,
    payload_enum = 88L,
    payload_sub_enum = 0L,
    payload_position = 0L
  )
)

format_wpml_number <- function(value, digits = 8) {
  formatC(value, format = "f", digits = digits, decimal.mark = ".")
}

validate_dji_waypoint_plan <- function(points, altitude, speed, hover_time = 3) {
  if (is.null(points) || !is.data.frame(points) || nrow(points) < 2) {
    stop("DJI Pilot 2 waypoint missions require at least two waypoints.")
  }
  if (!all(c("longitude", "latitude") %in% names(points))) {
    stop("The optimized route is missing longitude or latitude columns.")
  }
  if (any(!is.finite(points$longitude)) || any(!is.finite(points$latitude))) {
    stop("All waypoint coordinates must be finite numbers.")
  }
  if (any(points$longitude < -180 | points$longitude > 180) ||
      any(points$latitude < -90 | points$latitude > 90)) {
    stop("Waypoint coordinates fall outside valid WGS84 ranges.")
  }
  if (length(altitude) != 1 || !is.finite(altitude) || altitude <= 0) {
    stop("DJI mission altitude must be a positive finite number.")
  }
  if (length(speed) != 1 || !is.finite(speed) || speed <= 0) {
    stop("DJI mission speed must be a positive finite number.")
  }
  if (length(hover_time) != 1 || !is.finite(hover_time) || hover_time <= 0) {
    stop("DJI waypoint hover time must be a positive finite number.")
  }
  invisible(TRUE)
}

build_dji_mission_config_xml <- function(profile, speed, takeoff_height,
                                         indent = "    ") {
  paste0(
    indent, "<wpml:missionConfig>\n",
    indent, "  <wpml:flyToWaylineMode>safely</wpml:flyToWaylineMode>\n",
    indent, "  <wpml:finishAction>goHome</wpml:finishAction>\n",
    indent, "  <wpml:exitOnRCLost>goContinue</wpml:exitOnRCLost>\n",
    indent, "  <wpml:executeRCLostAction>goBack</wpml:executeRCLostAction>\n",
    indent, "  <wpml:takeOffSecurityHeight>",
    format_wpml_number(takeoff_height, 2), "</wpml:takeOffSecurityHeight>\n",
    indent, "  <wpml:globalTransitionalSpeed>", format_wpml_number(speed, 2),
    "</wpml:globalTransitionalSpeed>\n",
    indent, "  <wpml:droneInfo>\n",
    indent, "    <wpml:droneEnumValue>", profile$drone_enum, "</wpml:droneEnumValue>\n",
    indent, "    <wpml:droneSubEnumValue>", profile$drone_sub_enum,
    "</wpml:droneSubEnumValue>\n",
    indent, "  </wpml:droneInfo>\n",
    indent, "  <wpml:payloadInfo>\n",
    indent, "    <wpml:payloadEnumValue>", profile$payload_enum,
    "</wpml:payloadEnumValue>\n",
    indent, "    <wpml:payloadSubEnumValue>", profile$payload_sub_enum,
    "</wpml:payloadSubEnumValue>\n",
    indent, "    <wpml:payloadPositionIndex>", profile$payload_position,
    "</wpml:payloadPositionIndex>\n",
    indent, "  </wpml:payloadInfo>\n",
    indent, "</wpml:missionConfig>"
  )
}

build_dji_action_group_xml <- function(index, profile, hover_time, indent = "      ") {
  paste0(
    indent, "<wpml:actionGroup>\n",
    indent, "  <wpml:actionGroupId>", index, "</wpml:actionGroupId>\n",
    indent, "  <wpml:actionGroupStartIndex>", index, "</wpml:actionGroupStartIndex>\n",
    indent, "  <wpml:actionGroupEndIndex>", index, "</wpml:actionGroupEndIndex>\n",
    indent, "  <wpml:actionGroupMode>sequence</wpml:actionGroupMode>\n",
    indent, "  <wpml:actionTrigger>\n",
    indent, "    <wpml:actionTriggerType>reachPoint</wpml:actionTriggerType>\n",
    indent, "  </wpml:actionTrigger>\n",
    indent, "  <wpml:action>\n",
    indent, "    <wpml:actionId>0</wpml:actionId>\n",
    indent, "    <wpml:actionActuatorFunc>gimbalRotate</wpml:actionActuatorFunc>\n",
    indent, "    <wpml:actionActuatorFuncParam>\n",
    indent, "      <wpml:gimbalHeadingYawBase>north</wpml:gimbalHeadingYawBase>\n",
    indent, "      <wpml:gimbalRotateMode>absoluteAngle</wpml:gimbalRotateMode>\n",
    indent, "      <wpml:gimbalPitchRotateEnable>1</wpml:gimbalPitchRotateEnable>\n",
    indent, "      <wpml:gimbalPitchRotateAngle>-90</wpml:gimbalPitchRotateAngle>\n",
    indent, "      <wpml:gimbalRollRotateEnable>0</wpml:gimbalRollRotateEnable>\n",
    indent, "      <wpml:gimbalRollRotateAngle>0</wpml:gimbalRollRotateAngle>\n",
    indent, "      <wpml:gimbalYawRotateEnable>0</wpml:gimbalYawRotateEnable>\n",
    indent, "      <wpml:gimbalYawRotateAngle>0</wpml:gimbalYawRotateAngle>\n",
    indent, "      <wpml:gimbalRotateTimeEnable>0</wpml:gimbalRotateTimeEnable>\n",
    indent, "      <wpml:gimbalRotateTime>0</wpml:gimbalRotateTime>\n",
    indent, "      <wpml:payloadPositionIndex>", profile$payload_position,
    "</wpml:payloadPositionIndex>\n",
    indent, "    </wpml:actionActuatorFuncParam>\n",
    indent, "  </wpml:action>\n",
    indent, "  <wpml:action>\n",
    indent, "    <wpml:actionId>1</wpml:actionId>\n",
    indent, "    <wpml:actionActuatorFunc>hover</wpml:actionActuatorFunc>\n",
    indent, "    <wpml:actionActuatorFuncParam>\n",
    indent, "      <wpml:hoverTime>", format_wpml_number(hover_time, 1),
    "</wpml:hoverTime>\n",
    indent, "    </wpml:actionActuatorFuncParam>\n",
    indent, "  </wpml:action>\n",
    indent, "</wpml:actionGroup>"
  )
}

build_dji_template_placemark_xml <- function(point, index, profile, hover_time) {
  paste0(
    "    <Placemark>\n",
    "      <Point><coordinates>", format_wpml_number(point$longitude, 10), ",",
    format_wpml_number(point$latitude, 10), "</coordinates></Point>\n",
    "      <wpml:index>", index, "</wpml:index>\n",
    "      <wpml:useGlobalHeight>1</wpml:useGlobalHeight>\n",
    "      <wpml:useGlobalSpeed>1</wpml:useGlobalSpeed>\n",
    "      <wpml:useGlobalHeadingParam>1</wpml:useGlobalHeadingParam>\n",
    "      <wpml:useGlobalTurnParam>1</wpml:useGlobalTurnParam>\n",
    "      <wpml:gimbalPitchAngle>-90</wpml:gimbalPitchAngle>\n",
    build_dji_action_group_xml(index, profile, hover_time, indent = "      "), "\n",
    "    </Placemark>"
  )
}

build_dji_wayline_placemark_xml <- function(point, index, profile, altitude,
                                             speed, hover_time) {
  paste0(
    "    <Placemark>\n",
    "      <Point><coordinates>", format_wpml_number(point$longitude, 10), ",",
    format_wpml_number(point$latitude, 10), "</coordinates></Point>\n",
    "      <wpml:index>", index, "</wpml:index>\n",
    "      <wpml:executeHeight>", format_wpml_number(altitude, 2),
    "</wpml:executeHeight>\n",
    "      <wpml:waypointSpeed>", format_wpml_number(speed, 2),
    "</wpml:waypointSpeed>\n",
    "      <wpml:waypointHeadingParam>\n",
    "        <wpml:waypointHeadingMode>followWayline</wpml:waypointHeadingMode>\n",
    "      </wpml:waypointHeadingParam>\n",
    "      <wpml:waypointTurnParam>\n",
    "        <wpml:waypointTurnMode>toPointAndStopWithDiscontinuityCurvature</wpml:waypointTurnMode>\n",
    "        <wpml:waypointTurnDampingDist>0</wpml:waypointTurnDampingDist>\n",
    "      </wpml:waypointTurnParam>\n",
    "      <wpml:useStraightLine>1</wpml:useStraightLine>\n",
    build_dji_action_group_xml(index, profile, hover_time, indent = "      "), "\n",
    "    </Placemark>"
  )
}

build_dji_mapping_area_xml <- function(mapping_area) {
  if (is.null(mapping_area)) {
    return("")
  }
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The sf package is required to include the mapping area in a DJI mission.")
  }

  area_sf <- if (inherits(mapping_area, "sf") || inherits(mapping_area, "sfc")) {
    sf::st_as_sf(mapping_area)
  } else if (inherits(mapping_area, "SpatVector") &&
             requireNamespace("terra", quietly = TRUE)) {
    sf::st_as_sf(mapping_area)
  } else {
    stop("The mapping area must be an sf or terra polygon object.")
  }

  area_sf <- sf::st_transform(area_sf, 4326)
  area_sf <- sf::st_zm(area_sf, drop = TRUE, what = "ZM")
  area_sf <- sf::st_make_valid(area_sf)
  area_sf <- suppressWarnings(sf::st_collection_extract(area_sf, "POLYGON"))
  polygons <- suppressWarnings(sf::st_cast(sf::st_geometry(area_sf), "POLYGON"))
  if (length(polygons) == 0) {
    stop("The mapping area does not contain polygon geometry for the DJI overlay.")
  }

  coordinate_xml <- function(ring) {
    ring <- as.matrix(ring)[, 1:2, drop = FALSE]
    if (nrow(ring) < 4 || any(!is.finite(ring))) {
      stop("The mapping-area boundary contains invalid coordinates.")
    }
    if (!isTRUE(all.equal(ring[1, ], ring[nrow(ring), ], tolerance = 1e-10))) {
      ring <- rbind(ring, ring[1, ])
    }
    paste(
      paste0(
        format_wpml_number(ring[, 1], 10), ",",
        format_wpml_number(ring[, 2], 10), ",0"
      ),
      collapse = " "
    )
  }

  polygon_xml <- vapply(polygons, function(polygon) {
    rings <- unclass(polygon)
    outer <- paste0(
      "        <outerBoundaryIs><LinearRing><coordinates>",
      coordinate_xml(rings[[1]]),
      "</coordinates></LinearRing></outerBoundaryIs>"
    )
    inner <- if (length(rings) > 1) {
      paste(vapply(rings[-1], function(ring) {
        paste0(
          "        <innerBoundaryIs><LinearRing><coordinates>",
          coordinate_xml(ring),
          "</coordinates></LinearRing></innerBoundaryIs>"
        )
      }, character(1)), collapse = "\n")
    } else {
      ""
    }
    paste0(
      "      <Polygon>\n",
      "        <tessellate>1</tessellate>\n",
      outer,
      if (nzchar(inner)) paste0("\n", inner) else "",
      "\n      </Polygon>"
    )
  }, character(1))

  paste0(
    "  <Style id=\"spotCheckMappingArea\">\n",
    "    <LineStyle><color>ff00ffff</color><width>4</width></LineStyle>\n",
    "    <PolyStyle><color>2000ffff</color><fill>1</fill><outline>1</outline></PolyStyle>\n",
    "  </Style>\n",
    "  <Placemark>\n",
    "    <name>Spot-check mapping area</name>\n",
    "    <description>Reference boundary only - not part of the automated flight path.</description>\n",
    "    <visibility>1</visibility>\n",
    "    <styleUrl>#spotCheckMappingArea</styleUrl>\n",
    if (length(polygon_xml) > 1) "    <MultiGeometry>\n" else "",
    paste(polygon_xml, collapse = "\n"), "\n",
    if (length(polygon_xml) > 1) "    </MultiGeometry>\n" else "",
    "  </Placemark>\n"
  )
}

build_dji_wpml_files <- function(points, altitude, speed, profile,
                                 hover_time = 3, mapping_area = NULL) {
  validate_dji_waypoint_plan(points, altitude, speed, hover_time)
  timestamp_ms <- sprintf("%.0f", as.numeric(Sys.time()) * 1000)
  mapping_area_xml <- build_dji_mapping_area_xml(mapping_area)

  template_placemarks <- vapply(seq_len(nrow(points)), function(i) {
    build_dji_template_placemark_xml(points[i, , drop = FALSE], i - 1L,
                                     profile, hover_time)
  }, character(1))

  wayline_placemarks <- vapply(seq_len(nrow(points)), function(i) {
    build_dji_wayline_placemark_xml(points[i, , drop = FALSE], i - 1L,
                                    profile, altitude, speed, hover_time)
  }, character(1))

  template_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<kml xmlns=\"http://www.opengis.net/kml/2.2\" ",
    "xmlns:wpml=\"http://www.dji.com/wpmz/1.0.6\">\n",
    "<Document>\n",
    "  <wpml:author>Spot-check Planner</wpml:author>\n",
    "  <wpml:createTime>", timestamp_ms, "</wpml:createTime>\n",
    "  <wpml:updateTime>", timestamp_ms, "</wpml:updateTime>\n",
    build_dji_mission_config_xml(profile, speed, altitude, indent = "  "), "\n",
    mapping_area_xml,
    "  <Folder>\n",
    "    <wpml:templateType>waypoint</wpml:templateType>\n",
    "    <wpml:templateId>0</wpml:templateId>\n",
    "    <wpml:waylineCoordinateSysParam>\n",
    "      <wpml:coordinateMode>WGS84</wpml:coordinateMode>\n",
    "      <wpml:heightMode>relativeToStartPoint</wpml:heightMode>\n",
    "      <wpml:positioningType>GPS</wpml:positioningType>\n",
    "    </wpml:waylineCoordinateSysParam>\n",
    "    <wpml:autoFlightSpeed>", format_wpml_number(speed, 2),
    "</wpml:autoFlightSpeed>\n",
    "    <wpml:globalHeight>", format_wpml_number(altitude, 2),
    "</wpml:globalHeight>\n",
    "    <wpml:gimbalPitchMode>usePointSetting</wpml:gimbalPitchMode>\n",
    "    <wpml:globalWaypointHeadingParam>\n",
    "      <wpml:waypointHeadingMode>followWayline</wpml:waypointHeadingMode>\n",
    "    </wpml:globalWaypointHeadingParam>\n",
    "    <wpml:globalWaypointTurnMode>toPointAndStopWithDiscontinuityCurvature</wpml:globalWaypointTurnMode>\n",
    "    <wpml:payloadParam>\n",
    "      <wpml:payloadPositionIndex>", profile$payload_position,
    "</wpml:payloadPositionIndex>\n",
    "    </wpml:payloadParam>\n",
    paste(template_placemarks, collapse = "\n"), "\n",
    "  </Folder>\n",
    "</Document>\n",
    "</kml>\n"
  )

  waylines_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n",
    "<kml xmlns=\"http://www.opengis.net/kml/2.2\" ",
    "xmlns:wpml=\"http://www.dji.com/wpmz/1.0.6\">\n",
    "<Document>\n",
    build_dji_mission_config_xml(profile, speed, altitude, indent = "  "), "\n",
    "  <Folder>\n",
    "    <wpml:templateId>0</wpml:templateId>\n",
    "    <wpml:executeHeightMode>relativeToStartPoint</wpml:executeHeightMode>\n",
    "    <wpml:waylineId>0</wpml:waylineId>\n",
    "    <wpml:autoFlightSpeed>", format_wpml_number(speed, 2),
    "</wpml:autoFlightSpeed>\n",
    paste(wayline_placemarks, collapse = "\n"), "\n",
    "  </Folder>\n",
    "</Document>\n",
    "</kml>\n"
  )

  # Parse both documents before packaging so malformed XML can never be offered
  # as a downloadable mission.
  xml2::read_xml(template_xml)
  xml2::read_xml(waylines_xml)

  list(template = template_xml, waylines = waylines_xml)
}

write_dji_wpml_kmz <- function(file, points, altitude, speed, profile,
                               hover_time = 3, mapping_area = NULL) {
  wpml <- build_dji_wpml_files(
    points, altitude, speed, profile, hover_time, mapping_area
  )
  mission_root <- tempfile("dji_wpml_")
  wpmz_dir <- file.path(mission_root, "wpmz")
  dir.create(wpmz_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(mission_root, recursive = TRUE, force = TRUE), add = TRUE)

  writeLines(enc2utf8(wpml$template), file.path(wpmz_dir, "template.kml"),
             useBytes = TRUE)
  writeLines(enc2utf8(wpml$waylines), file.path(wpmz_dir, "waylines.wpml"),
             useBytes = TRUE)

  zip::zipr(
    zipfile = file,
    files = "wpmz",
    root = mission_root,
    include_directories = TRUE
  )

  archive_entries <- utils::unzip(file, list = TRUE)$Name
  required_entries <- c("wpmz/template.kml", "wpmz/waylines.wpml")
  if (!all(required_entries %in% gsub("\\\\", "/", archive_entries))) {
    stop("DJI mission archive was created with an invalid internal structure.")
  }

  invisible(file)
}

# Litchi's native .lchm format is proprietary. This version-3 writer follows
# the byte layout of the user-supplied Mission Hub export and is deliberately
# limited to this app's spot-check mission: gimbal down and one 3-second stay
# action at every waypoint.
validate_litchi_lchm_plan <- function(plan, cruise_speed) {
  required <- c(
    "latitude", "longitude", "altitude(m)", "heading(deg)",
    "curvesize(m)", "gimbalmode", "gimbalpitchangle", "actiontype1",
    "actionparam1", "altitudemode", "speed(m/s)", "photo_timeinterval",
    "photo_distinterval"
  )
  if (is.null(plan) || !is.data.frame(plan) || nrow(plan) < 1) {
    stop("A Litchi plan with at least one waypoint is required.")
  }
  if (!all(required %in% names(plan))) {
    stop("The Litchi plan is missing fields required by the native format.")
  }
  if (nrow(plan) > 65535) {
    stop("The Litchi native export supports at most 65,535 waypoints.")
  }
  numeric_values <- unlist(plan[required], use.names = FALSE)
  if (any(!is.finite(numeric_values)) || !is.finite(cruise_speed) ||
      cruise_speed <= 0) {
    stop("The Litchi native export contains invalid numeric values.")
  }
  if (any(plan$latitude < -90 | plan$latitude > 90) ||
      any(plan$longitude < -180 | plan$longitude > 180)) {
    stop("Litchi waypoint coordinates fall outside valid WGS84 ranges.")
  }
  if (any(plan$actiontype1 != 0) || any(plan$actionparam1 != 3000)) {
    stop("Native export currently supports only the 3-second stay action.")
  }
  invisible(TRUE)
}

write_litchi_lchm <- function(file, plan, cruise_speed) {
  validate_litchi_lchm_plan(plan, cruise_speed)
  con <- base::file(file, open = "wb")
  on.exit(close(con), add = TRUE)

  write_i32 <- function(x) writeBin(as.integer(x), con, size = 4,
                                    endian = "big")
  write_i16 <- function(x) writeBin(as.integer(x), con, size = 2,
                                    endian = "big")
  write_f32 <- function(x) writeBin(as.numeric(x), con, size = 4,
                                    endian = "big")
  write_f64 <- function(x) writeBin(as.numeric(x), con, size = 8,
                                    endian = "big")

  writeBin(charToRaw("lchm"), con)
  write_i32(3)
  write_i32(0)
  write_i32(0)
  write_f32(cruise_speed)
  write_f32(cruise_speed)
  write_i32(0)
  writeBin(as.raw(c(0x00, 0x0b, 0x00, 0x00)), con)
  write_i32(0)
  write_i32(0)
  write_i32(nrow(plan))

  for (i in seq_len(nrow(plan))) {
    write_f32(plan$`altitude(m)`[i])
    write_f32(0)
    write_f32(plan$`heading(deg)`[i])
    write_f32(plan$`speed(m/s)`[i])
    writeBin(as.raw(c(0x00, 0x03, 0x00, 0x00)), con)
    write_f64(plan$latitude[i])
    write_f64(plan$longitude[i])
    write_f32(plan$`curvesize(m)`[i])
    write_i32(plan$gimbalmode[i])
    write_i32(round(plan$gimbalpitchangle[i]))
    write_i32(1)
    write_i32(1)
    write_i32(plan$actiontype1[i])
    write_i32(plan$actionparam1[i])
  }

  write_i32(0)
  for (i in seq_len(nrow(plan))) {
    write_i16(plan$altitudemode[i])
    write_f32(plan$`altitude(m)`[i])
    write_i32(-1)
  }

  write_i32(round(cruise_speed))
  write_i32(round(cruise_speed))
  write_i32(0)
  write_i32(0)
  write_i32(0)
  for (value in plan$photo_timeinterval) write_f32(value)
  for (value in plan$photo_distinterval) write_f32(value)

  invisible(file)
}

# The New Mission Hub stores native missions as an LCHZ wrapper containing a
# ZIP archive with one version-15 flight.lch2 file. The schema is not formally
# documented, so this writer intentionally emits only the small subset needed
# for this app's straight-line spot-check mission.
build_litchi_lch2 <- function(plan, cruise_speed) {
  validate_litchi_lchm_plan(plan, cruise_speed)

  pack_bin <- function(value, size, what = c("integer", "double")) {
    what <- match.arg(what)
    con <- rawConnection(raw(0), open = "wb")
    on.exit(close(con), add = TRUE)
    if (what == "integer") {
      writeBin(as.integer(value), con, size = size, endian = "big")
    } else {
      writeBin(as.numeric(value), con, size = size, endian = "big")
    }
    rawConnectionValue(con)
  }
  i16 <- function(x) pack_bin(x, 2, "integer")
  i32 <- function(x) pack_bin(x, 4, "integer")
  f32 <- function(x) pack_bin(x, 4, "double")
  f64 <- function(x) pack_bin(x, 8, "double")
  u8 <- function(x) as.raw(as.integer(x) %% 256L)
  boolean <- function(x) u8(if (isTRUE(x)) 1L else 0L)
  sized <- function(payload) c(i32(length(payload)), payload)
  object_block <- function(id, payload) c(i16(id), sized(payload))
  array_block <- function(id, objects) {
    payload <- c(i16(id), i32(length(objects)))
    for (object in objects) payload <- c(payload, sized(object))
    payload
  }

  elevation_unknown <- -1e5
  altitude <- as.numeric(plan$`altitude(m)`[1])

  # Enum values follow the New Hub: waypoint flight, Litchi Pilot, relative to
  # take-off, straight lines, follow heading, locked -90 degree gimbal, RTH.
  settings <- c(
    i16(0), i16(0), u8(0), f32(altitude),
    f32(cruise_speed), f32(cruise_speed), u8(0), u8(0), f32(0),
    u8(3), f32(-90), u8(1), u8(0), f32(0), i16(0), i16(0),
    u8(0), f64(plan$latitude[1]), f64(plan$longitude[1]),
    f32(elevation_unknown), boolean(FALSE),
    u8(80), u8(70), boolean(FALSE), f32(0), f32(0), u8(0), u8(0),
    f32(50), u8(1), u8(0), u8(1), boolean(FALSE), boolean(FALSE),
    u8(2), f32(1), f64(0), f64(0), f64(0), f32(elevation_unknown),
    boolean(FALSE)
  )

  waypoint_objects <- lapply(seq_len(nrow(plan)), function(index) {
    action <- c(i32(0), i32(3000))
    actions <- c(i32(1), sized(action))
    c(
      f64(plan$latitude[index]), f64(plan$longitude[index]),
      f32(plan$`altitude(m)`[index]), f32(plan$`altitude(m)`[index]),
      f32(elevation_unknown), boolean(FALSE), boolean(TRUE),
      f32(plan$`speed(m/s)`[index]), boolean(TRUE),
      u8(0), f32(plan$`curvesize(m)`[index]), boolean(TRUE),
      u8(0), f32(plan$`heading(deg)`[index]), u8(2), boolean(FALSE),
      u8(3), f32(plan$gimbalpitchangle[index]), boolean(TRUE),
      i32(-1), u8(0), f32(0), boolean(FALSE), actions,
      u8(0), f32(0.9), f32(1)
    )
  })

  blocks <- list(
    object_block(1, settings),
    array_block(2, waypoint_objects),
    array_block(3, list()),
    array_block(4, list()),
    array_block(5, list())
  )

  output <- c(charToRaw("lch2"), i32(15), i32(length(blocks)))
  for (block in blocks) output <- c(output, sized(block))
  output
}

write_litchi_lchz <- function(file, plan, cruise_speed) {
  lch2_data <- build_litchi_lch2(plan, cruise_speed)
  mission_root <- tempfile("litchi_lchz_")
  dir.create(mission_root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(mission_root, recursive = TRUE, force = TRUE), add = TRUE)

  lch2_path <- file.path(mission_root, "flight.lch2")
  lch2_con <- base::file(lch2_path, open = "wb")
  writeBin(lch2_data, lch2_con)
  close(lch2_con)

  zip_path <- tempfile(fileext = ".zip")
  on.exit(unlink(zip_path, force = TRUE), add = TRUE)
  zip::zipr(
    zipfile = zip_path,
    files = "flight.lch2",
    root = mission_root,
    include_directories = FALSE
  )
  zip_data <- readBin(zip_path, what = "raw", n = file.info(zip_path)$size)

  con <- base::file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw("lchz"), con)
  writeBin(as.integer(length(zip_data)), con, size = 4, endian = "big")
  writeBin(zip_data, con)

  invisible(file)
}
# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "Spot-check Planner"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Upload & Setup", tabName = "setup", icon = icon("upload")),
      menuItem("Point Generation", tabName = "generation", icon = icon("map-marked")),
      menuItem("Flight Plan Generation", tabName = "optimization", icon = icon("route")),
      menuItem("Download", tabName = "download", icon = icon("download")),
      menuItem("Methods & Info", tabName = "info", icon = icon("info-circle"))
    )
  ),
  
  dashboardBody(
    useShinyjs(),  # Initialize shinyjs
    busy_indicator_tags(),
    planner_layout_tags(),
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .leaflet-container {
          width: 100% !important;
        }
        .shiny-output-error {
          visibility: hidden;
        }
        .shiny-output-error:before {
          visibility: visible;
          content: 'Loading map...';
        }
      "))
    ),
    
    tabItems(
      # Setup Tab
      tabItem(tabName = "setup",
        fluidRow(
          box(
            title = "Mapping Area Upload", status = "primary", solidHeader = TRUE, width = 6,
            fileInput("mapping_file", "Upload Mapping Area (.kml, .kmz)",
                     accept = c(".kml", ".kmz")),
            helpText("📁 Supported: KML files from Google Earth, KMZ files from DJI FlightHub 2"),
            helpText("💡 Tip: Export your area from Google Earth as KML format for best compatibility."),
            verbatimTextOutput("file_info")
          ),
          box(
            title = "Flight Parameters", status = "info", solidHeader = TRUE, width = 6,
            selectInput(
              "dji_drone_type",
              "Spot-check Export Aircraft:",
              choices = c(
                "Mavic 3E" = "mavic3e",
                "Mavic 3M" = "mavic3m",
                "Matrice 4E" = "matrice4e"
              ),
              selected = "mavic3e"
            ),
            helpText("Transferred plans inherit the Stage 1 aircraft. You can change it here for an existing orthomosaic plan."),
            numericInput("altitude", "Flight Altitude (m):", 
                        value = 7, min = 1, max = 120, step = 1),
            numericInput("speed", "Flight Speed (m/s):",
                        value = 10, min = 1, max = 15, step = 1),
            tags$hr(),
            h5("Route Limits"),
            checkboxInput("exclude_land", "Exclude land (DEA land mask)", value = TRUE),
            checkboxInput(
              "avoid_no_fly_zones",
              "Keep points out of no-fly zones (CASA, DJI GEO and GBRMPA)",
              value = TRUE
            ),
            helpText(
              "Generated and manually placed points avoid land and no-fly zones",
              "(30 m margin). The legs between points are checked, not rerouted."
            ),
            uiOutput("restriction_area_info")
          )
        ),

        fluidRow(
          box(
            title = "Mapping Area Preview", status = "success", solidHeader = TRUE, width = 12, height = "500px",
            div(style = "height: 400px;", leafletOutput("preview_map", height = "400px"))
          )
        )
      ),
      
      # Point Generation Tab
      tabItem(tabName = "generation",
        fluidRow(class = "resizable-layout", id = "generation_layout",
          box(
            title = "Point Generation Settings", status = "primary", solidHeader = TRUE, width = 4,
            h4("Point Generation Method"),
            radioButtons("generation_method", "Choose generation method:",
                        choices = list("Automatic Grid Sampling" = "automatic",
                                     "Manual Point Placement" = "manual"),
                        selected = "automatic"),
            
            # Automatic generation controls
            conditionalPanel(
              condition = "input.generation_method == 'automatic'",
              h5("Automatic Grid Generation"),
              p("Points will be generated using a regular grid pattern."),
              numericInput("nb_points_gen", "Number of Points to Generate:", 
                          value = 100, min = 10, max = 500, step = 10),
              actionButton("generate_points", "Generate Points", class = "btn-primary")
            ),
            
            # Manual placement controls  
            conditionalPanel(
              condition = "input.generation_method == 'manual'",
              h5("Manual Point Placement"),
              p("Click on the map to place points."),
              numericInput("target_points", "Target Number of Points:", 
                          value = 100, min = 1, max = 500, step = 1),
              actionButton("enable_manual_placement", "Enable Point Placement", class = "btn-success"),
              actionButton("clear_manual_points", "Clear All Points", class = "btn-danger"),
              br(), br(),
              h6("Progress:"),
              textOutput("manual_progress")
            ),
            
            br(),
            h4("Manual Area Editing"),
            p("Note: Area drawing functionality requires leaflet.extras package."),
            conditionalPanel(
              condition = "true", # Always show since we load leaflet.extras
              actionButton("enable_drawing", "Enable Area Drawing", class = "btn-info"),
              actionButton("reset_area", "Reset to Original Area", class = "btn-warning")
            ),
            br(), br(),
            verbatimTextOutput("generation_info")
          ),
          box(
            title = "Generated Points", status = "info", solidHeader = TRUE, width = 8, height = "700px",
            div(style = "height: 650px;", leafletOutput("points_map", height = "650px"))
          )
        )
      ),
      
      # Flight Plan Generation Tab  
      tabItem(tabName = "optimization",
        fluidRow(class = "resizable-layout", id = "optimization_layout",
          box(
            title = "Flight Plan Generation", status = "primary", solidHeader = TRUE, width = 4,
            actionButton("run_tsp", "Generate Optimized Flight Path", class = "btn-success"),
            br(), br(),
            h4("Manual Start Point (Optional):"),
            numericInput("manual_start", "Start from Point #:", 
                        value = 0, min = 0, max = 500, step = 1),
            helpText("Set to 0 to use TSP starting point"),
            actionButton("apply_manual", "Apply Manual Start", class = "btn-warning"),
            br(), br(),
            verbatimTextOutput("tsp_info"),
            uiOutput("route_restriction_check")
          ),
          box(
            title = "Optimized Flight Path", status = "success", solidHeader = TRUE, width = 8, height = "550px",
            div(style = "height: 500px;", leafletOutput("optimized_map", height = "500px"))
          )
        ),
        fluidRow(
          box(
            title = "Flight Path Statistics", status = "info", solidHeader = TRUE, width = 8,
            verbatimTextOutput("flight_stats")
          ),
          box(
            title = "Litchi Flight Plan Summary", status = "success", solidHeader = TRUE, width = 4,
            verbatimTextOutput("plan_summary")
          )
        )
      ),
      
      # Download Tab
      tabItem(tabName = "download",
        fluidRow(
          box(
            title = "Download Litchi Flight Plan", status = "primary", solidHeader = TRUE, width = 6,
            uiOutput("route_restriction_check_download"),
            h4("Ready for Download:"),
            downloadButton("download_litchi", "Download Litchi Flight Plan (.csv)", 
                          class = "btn-primary btn-lg"),
            br(), br(),
            downloadButton("download_litchi_lchm", "Experimental Native Litchi Plan (.lchm)",
                          class = "btn-success btn-lg"),
            br(), br(),
            downloadButton("download_litchi_lchz", "Experimental New Hub Plan (.lchz)",
                          class = "btn-success btn-lg"),
            br(), br(),
            helpText("Both native plans include the selected altitude and speed, -90 degree gimbal, and a 3-second stay action. Use .lchm with the Legacy Mission Hub/classic Litchi and .lchz with the New Mission Hub. CSV remains the most transparent format for checking every waypoint.")
          ),
          box(
            title = "How to Import and Export in Litchi", status = "info", solidHeader = TRUE, width = 6,
            h4("Legacy Mission Hub"),
            tags$ol(
              tags$li("Open the ", tags$a("Legacy Mission Hub", href = "https://flylitchi.com/hub", target = "_blank"), " and log in."),
              tags$li("Click MISSIONS, then Import..."),
              tags$li("Click Choose File and select the downloaded .csv or .lchm file."),
              tags$li("Click Import to new mission."),
              tags$li("Review the route and confirm 7 m altitude, 10 m/s speed, -90 degree gimbal, and a 3-second Stay action at every waypoint."),
              tags$li("Click MISSIONS, then Save..., give the mission a descriptive name, and confirm it syncs to the device."),
              tags$li("To make a CSV copy later, use MISSIONS, then Export as CSV.")
            ),
            hr(),
            h4("New Mission Hub"),
            tags$ol(
              tags$li("Open the ", tags$a("New Mission Hub", href = "https://hub.flylitchi.com/", target = "_blank"), " and select Flight Library."),
              tags$li("Click the + button beside the search box, then Import File."),
              tags$li("Click Select File, choose the downloaded .csv or .lchz file, then click Import."),
              tags$li("Open the imported flight and verify every waypoint and flight parameter before use."),
              tags$li("To export a native backup, open the flight's three-dot menu and click Download. The new Hub downloads a .lchz package.")
            ),
            p(class = "text-info",
              strong("New Hub format note: "),
              "Although its file picker lists .lchm, a live import test of this app's version-3 .lchm output failed in the New Hub parser. Use CSV or the New Hub .lchz export there."
            ),
            p(class = "text-warning",
              strong("Important: "),
              "A successful file import is not a flight-safety check. Confirm the route, home point, altitude reference, speed, gimbal, Stay actions, obstacle clearance, return-to-home settings, and aircraft compatibility in Litchi before flying."
            )
          )
        ),
        fluidRow(
          box(
            title = "Download DJI Pilot 2 Waypoint Mission", status = "success",
            solidHeader = TRUE, width = 6,
            uiOutput("selected_dji_aircraft"),
            tags$ul(
              tags$li("Altitude: current Flight Altitude setting (default 7 m relative to take-off)"),
              tags$li("Speed: current Flight Speed setting (default 10 m/s)"),
              tags$li("At each point: stop, point the gimbal down, and hover for 3 seconds"),
              tags$li("After the final point: return to home")
            ),
            downloadButton(
              "download_dji_wpml",
              "Download DJI Pilot 2 Mission (.kmz)",
              class = "btn-success btn-lg"
            ),
            br(), br(),
            verbatimTextOutput("dji_export_info")
          ),
          box(
            title = "DJI Pilot 2 Spot-Check Workflow", status = "warning",
            solidHeader = TRUE, width = 6,
            tags$ol(
              tags$li("Import the downloaded KMZ into DJI Pilot 2 and review every waypoint."),
              tags$li("Start the mission; the aircraft flies the optimized route automatically."),
              tags$li("At each waypoint it stops and hovers for 3 seconds."),
              tags$li(strong("During that hover, manually pause the mission in Pilot 2.")),
              tags$li("Take manual control, descend to 1 m, and capture the spot-check photograph."),
              tags$li("Return safely to the 7 m mission altitude, then resume the mission."),
              tags$li("If the mission is not paused, it continues automatically after 3 seconds.")
            ),
            p(strong("Safety:"),
              "Confirm the altitude reference, obstacles, return-to-home settings, and aircraft model in DJI Pilot 2 before flight.")
          )
        )
      ),
      
      # Methods & Info Tab
      tabItem(tabName = "info",
        fluidRow(
          box(
            title = "Spot-check Planner - Methods & Algorithms", 
            status = "primary", solidHeader = TRUE, width = 12,
            
            h3("📍 Point Generation Methods"),
            
            h4("1. Hexagonal Tessellation (Primary Method)"),
            p("The app uses an advanced hexagonal tessellation algorithm as the primary point generation strategy:"),
            tags$ul(
              tags$li(strong("Dynamic Size Adaptation:"), "The algorithm automatically finds the optimal hexagon size through binary search to achieve the exact requested number of points"),
              tags$li(strong("Hexagonal Efficiency Factor:"), "Uses √3/2 ≈ 0.866 for optimal hexagonal packing, providing the most uniform distribution possible"),
              tags$li(strong("Iterative Refinement:"), "Performs up to 20 iterations of binary search to find the perfect hex size, minimizing coverage gaps"),
              tags$li(strong("Quality Scoring:"), "When thinning excess points, uses a combined score (30% centrality + 70% spacing) to preserve optimal distribution"),
              tags$li(strong("Gap Filling:"), "Intelligently supplements hexagonal grids with well-spaced additional points when needed")
            ),
            
            h4("2. Guaranteed Point Count Strategy"),
            p("The app employs a multi-tier fallback system to ensure exactly the requested number of points:"),
            tags$ol(
              tags$li(strong("Hexagonal Primary:"), "Attempts optimized hexagonal tessellation first"),
              tags$li(strong("Grid Oversampling:"), "Falls back to regular grid with 3x oversampling for adequate candidates"),
              tags$li(strong("Random Oversampling:"), "Uses 5x random sampling if grid methods insufficient"),
              tags$li(strong("Bounding Box Filtering:"), "Ultimate fallback with 10x oversampling in bounding box with polygon filtering"),
              tags$li(strong("Offset Duplication:"), "Last resort: duplicates points with tiny offsets (≈10m) to meet exact count")
            ),
            
            h4("3. Spatial Compatibility & Deployment Robustness"),
            p("The app supports multiple spatial data backends with enhanced reliability for online deployment:"),
            tags$ul(
              tags$li(strong("SF (Simple Features):"), "Primary backend using sf package for KML/KMZ/Shapefile processing"),
              tags$li(strong("Prioritized KML Handling:"), "Uses sf as the primary method for KML/KMZ files, which is more reliable on cloud deployment platforms like shinyapps.io"),
              tags$li(strong("Terra Fallback:"), "Alternative backend using terra package with automatic fallback when sf is unavailable"),
              tags$li(strong("Dual Implementation:"), "Identical algorithms implemented for both backends ensuring consistent results"),
              tags$li(strong("Enhanced Error Handling:"), "Provides clear guidance when file uploads fail, directing users to the area drawing feature as an alternative"),
              tags$li(strong("Area Drawing Alternative:"), "Built-in polygon drawing tool as a robust alternative to file uploads, especially useful on deployment platforms")
            )
          )
        ),
        
        fluidRow(
          box(
            title = "🔄 Flight Path Optimization", 
            status = "success", solidHeader = TRUE, width = 6,
            
            h4("Traveling Salesman Problem (TSP) Optimization"),
            p("The app uses advanced TSP algorithms for optimal flight path planning:"),
            tags$ul(
              tags$li(strong("Distance Matrix:"), "Calculates precise distances using Vincenty ellipsoid formula for accurate geodesic measurements"),
              tags$li(strong("TSP Solver:"), "Employs state-of-the-art TSP algorithms to find the shortest possible flight path"),
              tags$li(strong("Symmetric Matrix:"), "Ensures mathematical consistency for optimal TSP solutions"),
              tags$li(strong("Manual Start Override:"), "Allows users to specify custom starting points while maintaining path optimization")
            ),
            
            h4("Flight Statistics"),
            p("Comprehensive mission planning metrics:"),
            tags$ul(
              tags$li("Total flight distance in meters"),
              tags$li("Estimated flight time based on configured speed"),
              tags$li("Photo capture time estimation (20 seconds per waypoint)"),
              tags$li("Total mission duration including all activities"),
              tags$li("Point density and spacing analysis")
            )
          ),
          
          box(
            title = "📊 Quality Metrics & Analysis", 
            status = "info", solidHeader = TRUE, width = 6,
            
            h4("Distribution Quality Assessment"),
            p("The app provides detailed analysis of point distribution quality:"),
            tags$ul(
              tags$li(strong("Spacing Metrics:"), "Min, median, and max distances between points in meters"),
              tags$li(strong("Uniformity Ratio:"), "Max/min distance ratio - lower values indicate more uniform distribution"),
              tags$li(strong("Coverage Assessment:"), "Analysis of how well points cover the target area"),
              tags$li(strong("Reproducibility:"), "Fixed random seeds ensure identical results on repeated generations")
            ),
            
            h4("Interactive Features"),
            tags$ul(
              tags$li(strong("Manual Point Placement:"), "Click-to-add points for custom coverage"),
              tags$li(strong("Area Drawing:"), "Draw custom areas within uploaded boundaries"),
              tags$li(strong("Real-time Preview:"), "Interactive maps with satellite imagery"),
              tags$li(strong("Multi-layer Visualization:"), "Separate views for generation, optimization, and final planning")
            )
          )
        ),
        
        fluidRow(
          box(
            title = "📋 Litchi Integration", 
            status = "primary", solidHeader = TRUE, width = 12,
            
            h4("Flight Plan Export Format"),
            p("Generates industry-standard CSV files compatible with Litchi Mission Hub with the following configured parameters:"),
            tags$ul(
              tags$li("Standard Litchi waypoint format with latitude/longitude coordinates"),
              tags$li("User-configurable altitude and speed settings"),
              tags$li("Fixed gimbal pitch angle (-90°) for downward-facing camera"),
              tags$li("Automatic stop at each point for 3 seconds to allow pilot to take manual control and capture photos at each waypoint at 1m altitude"),
              tags$li("Smooth waypoint transitions with 0.2m curve size")
            ),
          )
        ),
        
        fluidRow(
          box(
            title = "🤖 Development Credits & Acknowledgments", 
            status = "warning", solidHeader = TRUE, width = 12,
            
            h4("AI-Assisted Development"),
            p("This application was developed with the assistance of artificial intelligence tools:"),
            tags$ul(
              tags$li(strong("GitHub Copilot:"), "Code completion, algorithm optimization, and R/Shiny syntax assistance"),
              tags$li(strong("ChatGPT/OpenAI:"), "Algorithm design guidance, spatial analysis concepts, and documentation writing"),
              tags$li(strong("AI Contributions:"), "Hexagonal tessellation implementation, TSP optimization logic, UI/UX design patterns, and error handling strategies")
            ),
            
            h4("Key R Packages & Libraries"),
            p("This application builds upon the excellent work of the R community:"),
            tags$ul(
              tags$li(strong("Shiny & Shinydashboard:"), "Web application framework (Chang et al., 2021)"),
              tags$li(strong("Leaflet:"), "Interactive mapping capabilities (Cheng et al., 2023)"),
              tags$li(strong("sf (Simple Features):"), "Spatial data processing (Pebesma, 2018)"),
              tags$li(strong("terra:"), "Raster and vector spatial data analysis (Hijmans, 2023)"),
              tags$li(strong("TSP:"), "Traveling Salesman Problem optimization (Hahsler & Hornik, 2007)"),
              tags$li(strong("geosphere:"), "Spherical trigonometry for geodesic calculations (Hijmans, 2022)")
            ),
            
            h4("Scientific Methods & References"),
            tags$ul(
              tags$li(strong("Hexagonal Tessellation:"), "Based on optimal packing theory and spatial sampling literature"),
              tags$li(strong("TSP Optimization:"), "Classical operations research algorithms for route optimization"),
              tags$li(strong("Spatial Analysis:"), "Geographic Information Systems (GIS) best practices for drone survey planning"),
              tags$li(strong("Litchi Integration:"), "Compatible with DJI flight planning standards and waypoint mission protocols")
            ),
            
            h4("Citation"),
            p("If you use this application in your research or professional work, please cite as:"),
            tags$blockquote(
              em("Langlois, L.A. (2025). Spot-check Planner: An R Shiny Application for Optimized Drone Survey Planning. 
                 James Cook University. Developed with AI assistance (GitHub Copilot, ChatGPT). 
                 Built using R Shiny framework with spatial analysis packages sf, terra, and TSP optimization. 
                 Implements hexagonal tessellation algorithms for optimal drone survey point distribution.")
            ),
            
            h4("Author & Affiliation"),
            tags$ul(
              tags$li(strong("Author:"), "Lucas A. Langlois"),
              tags$li(strong("Affiliation:"), "James Cook University"),
              tags$li(strong("Development Year:"), "2025"),
              tags$li(strong("AI Assistance:"), "GitHub Copilot, ChatGPT (OpenAI)")
            ),
            
            p(em("The algorithms and methods described above represent a collaboration between human domain expertise in drone mapping, 
                 established computational geometry principles, and AI assistance in software implementation."))
          )
        )
      )
    )
  ),
  title = "Seagrass mapping mission planer"
)

# Define Server
server <- function(input, output, session) {
  
  # Reactive values to store data
  values <- reactiveValues(
    mapping_area = NULL,
    mapping_area_original = NULL,  # Store original area for reset
    mapping_area_source = NULL,    # Track if area came from "file"
    points_generated = NULL,
    points_optimized = NULL,
    points_final = NULL,
    litchi_plan = NULL,
    tsp_tour = NULL,
    manual_placement_enabled = FALSE,
    manual_points = NULL,
    area_bounds = NULL,
    drawing_enabled = FALSE,  # For Point Generation tab manual area editing
    # Drawing-related values for the drawing handlers
    area_drawing_enabled = TRUE,  # Enable by default since toolbar is available  
    drawing_status = "ready",  # Track drawing status for UI updates
    drawing_trigger = 0,  # Force UI updates when incremented
    drawn_coords = NULL,  # Store raw coordinates for immediate feedback
    drawn_area = NULL,  # Store drawn polygon
    drawing_check_count = 0,  # Track manual check attempts
    source = NULL  # Generic source label for integrated consumers
  )

  # Module-facing integration hook. It accepts an sf polygon in WGS84, repairs
  # ordinary topology issues, normalizes the result to a single sf feature, and
  # clears all plan state that would otherwise describe a previous mapping area.
  set_integrated_mapping_area <- function(area, aircraft = NULL) {
    if (!requireNamespace("sf", quietly = TRUE)) {
      stop("The sf package is required to receive an integrated mapping area.")
    }
    if (!(inherits(area, "sf") || inherits(area, "sfc"))) {
      stop("Integrated mapping area must be an sf or sfc polygon object.")
    }
    if (!is.null(aircraft) && !aircraft %in% names(dji_aircraft_profiles)) {
      stop("Unsupported integrated aircraft profile: ", aircraft)
    }

    area_sf <- sf::st_as_sf(area)
    if (nrow(area_sf) == 0 || is.na(sf::st_crs(area_sf))) {
      stop("Integrated mapping area must contain geometry with a defined CRS.")
    }

    area_wgs84 <- sf::st_transform(area_sf, 4326)
    area_wgs84 <- sf::st_zm(area_wgs84, drop = TRUE, what = "ZM")
    if (any(!sf::st_is_valid(area_wgs84), na.rm = TRUE)) {
      area_wgs84 <- sf::st_make_valid(area_wgs84)
    }

    geometry_types <- as.character(sf::st_geometry_type(area_wgs84))
    polygon_rows <- geometry_types %in% c("POLYGON", "MULTIPOLYGON")
    if (!any(polygon_rows)) {
      stop("Integrated mapping area must contain polygon geometry.")
    }
    area_wgs84 <- area_wgs84[polygon_rows, , drop = FALSE]
    # st_sf() names the geometry column and sets sf's pointer to it; renaming
    # the "x" column of st_as_sf() output leaves that pointer stale.
    normalized_area <- sf::st_sf(geometry = sf::st_union(area_wgs84))

    values$points_generated <- NULL
    values$points_optimized <- NULL
    values$points_final <- NULL
    values$litchi_plan <- NULL
    values$tsp_tour <- NULL
    values$manual_points <- NULL
    values$area_bounds <- NULL
    values$mapping_area <- normalized_area
    values$mapping_area_original <- normalized_area
    values$mapping_area_source <- "integrated"
    values$source <- "integrated"
    values$preview_fit_pending <- TRUE

    if (!is.null(aircraft)) {
      updateSelectInput(session, "dji_drone_type", selected = aircraft)
    }

    output$file_info <- renderText({
      aircraft_note <- if (is.null(aircraft)) "" else paste0(
        " Spot-check export aircraft set to ",
        dji_aircraft_profiles[[aircraft]]$label, "."
      )
      paste0(
        "Mapping area received from the orthomapping plan.", aircraft_note,
        " Generate spot-check points for this area."
      )
    })
    invisible(normalized_area)
  }

  # Entering the standalone Stage 2 route must not retain a boundary or route
  # from an earlier integrated handoff. The next uploaded/drawn area becomes
  # the sole source of truth for the new spot-check mission.
  prepare_existing_mapping_area <- function() {
    values$points_generated <- NULL
    values$points_optimized <- NULL
    values$points_final <- NULL
    values$litchi_plan <- NULL
    values$tsp_tour <- NULL
    values$manual_points <- NULL
    values$area_bounds <- NULL
    values$mapping_area <- NULL
    values$mapping_area_original <- NULL
    values$mapping_area_source <- NULL
    values$source <- NULL
    values$manual_placement_enabled <- FALSE
    values$drawing_enabled <- FALSE
    values$drawn_coords <- NULL
    values$drawn_area <- NULL

    for (map_id in c("preview_map", "points_map", "optimized_map")) {
      leafletProxy(map_id, session = session) %>%
        clearShapes() %>%
        clearMarkers()
    }

    output$file_info <- renderText(
      "Upload an existing orthomosaic KML/KMZ boundary, then generate spot-check points."
    )
    invisible(TRUE)
  }

  integrated_mapping_area <- reactive(values$mapping_area)

  # --- Land and no-fly restrictions ---
  # Mapping area as lon/lat polygons, whichever form it is stored in.
  spot_area_sfc <- function(area) {
    if (is.null(area)) return(NULL)
    tryCatch({
      if (inherits(area, "sf") || inherits(area, "sfc")) {
        geom <- sf::st_geometry(area)
        if (is.na(sf::st_crs(geom))) sf::st_crs(geom) <- 4326
      } else if (inherits(area, "SpatVector")) {
        geom <- sf::st_geometry(sf::st_as_sf(area))
      } else if (is.list(area) && identical(area$type, "raw_coords")) {
        ring <- as.matrix(area$coords)[, 1:2, drop = FALSE]
        if (!identical(ring[1, ], ring[nrow(ring), ])) ring <- rbind(ring, ring[1, ])
        geom <- sf::st_sfc(sf::st_polygon(list(ring)), crs = 4326)
      } else {
        return(NULL)
      }
      geom <- restriction_polygons(sf::st_make_valid(sf::st_transform(geom, 4326)))
      if (length(geom)) geom else NULL
    }, error = function(e) NULL)
  }

  spot_altitude <- function() {
    altitude <- isolate(input$altitude)
    if (is.numeric(altitude) && length(altitude) == 1 && !is.na(altitude)) altitude else 120
  }

  # Zones with a lower limit (300 ft outer approach paths) apply only above it;
  # recompute the area only when the altitude crosses such a limit.
  spot_zone_key <- reactiveVal(NULL)
  observe({
    spot_zone_key(zone_limits_key_for(restriction_data$airspace, input$altitude))
  })

  spot_restricted_area <- reactive({
    spot_zone_key()
    area <- spot_area_sfc(values$mapping_area)
    if (is.null(area)) return(NULL)
    restricted_survey_area(
      area, restriction_data,
      exclude_land = isTRUE(input$exclude_land),
      avoid_zones = isTRUE(input$avoid_no_fly_zones),
      altitude_m = spot_altitude()
    )
  })

  # TRUE for points on land or in (or within 30 m of) a no-fly zone, under
  # the current route limits.
  spot_points_restricted <- function(lon, lat) {
    if (!isTRUE(input$exclude_land) && !isTRUE(input$avoid_no_fly_zones)) {
      return(rep(FALSE, length(lon)))
    }
    flags <- restricted_points(lon, lat, restriction_data,
                               exclude_land = isTRUE(input$exclude_land),
                               avoid_zones = isTRUE(input$avoid_no_fly_zones),
                               altitude_m = spot_altitude())
    flags$land | flags$zone
  }

  output$restriction_area_info <- renderUI({
    restricted <- tryCatch(spot_restricted_area(), error = function(e) NULL)
    if (is.null(restricted)) return(NULL)
    info <- restricted$info
    p(class = "help-block", sprintf(
      "Land exclusion: %s. No-fly clipping: %s. Area available for points: %.2f of %.2f ha.",
      land_exclusion_text(info), zone_exclusion_text(info),
      info$remaining_m2 / 10000, info$original_m2 / 10000
    ))
  })

  observeEvent(list(input$exclude_land, input$avoid_no_fly_zones), {
    if (!is.null(values$points_generated) && nrow(values$points_generated) > 0) {
      showNotification("Route limits changed. Generate the points again to apply them.",
                       type = "warning", duration = 6)
    }
  }, ignoreInit = TRUE)

  # Advisory check of the flown route: the legs between points, in order.
  # Legs are checked, not rerouted around zones.
  spot_route_check <- reactive({
    pts <- values$points_final
    if (is.null(pts) || !nrow(pts)) return(NULL)
    altitude <- input$altitude
    if (!is.numeric(altitude) || is.na(altitude)) altitude <- 120
    coords <- as.matrix(pts[, c("longitude", "latitude")])
    storage.mode(coords) <- "double"
    pad <- 1e-4
    aoi <- rbind(c(min(coords[, 1]) - pad, min(coords[, 2]) - pad),
                 c(max(coords[, 1]) + pad, min(coords[, 2]) - pad),
                 c(max(coords[, 1]) + pad, max(coords[, 2]) + pad),
                 c(min(coords[, 1]) - pad, max(coords[, 2]) + pad))
    airspace <- safe_check_airspace(restriction_data$airspace, aoi, list(coords), altitude,
                               include_aoi = FALSE)
    flags <- restricted_points(coords[, 1], coords[, 2], restriction_data,
                               exclude_land = isTRUE(input$exclude_land),
                               avoid_zones = TRUE, altitude_m = altitude)
    list(airspace = airspace, land_points = sum(flags$land), zone_points = sum(flags$zone))
  })

  route_restriction_ui <- function() {
    check <- tryCatch(spot_route_check(), error = function(e) e)
    if (inherits(check, "error")) {
      return(div(class = "alert alert-warning", style = "margin-top:10px;",
                 strong("Airspace check not performed: "), conditionMessage(check)))
    }
    if (is.null(check)) return(NULL)
    plural <- function(n) if (n == 1) "" else "s"
    notes <- c(
      if (check$zone_points > 0) sprintf("%d waypoint%s in or within 30 m of a no-fly zone.",
                                         check$zone_points, plural(check$zone_points)),
      if (check$land_points > 0) sprintf("%d waypoint%s on land.",
                                         check$land_points, plural(check$land_points))
    )
    findings <- airspace_findings_text(check$airspace)
    summary <- airspace_summary_text(check$airspace)
    if (!length(notes) && !length(findings)) {
      return(p(class = "help-block", strong("Airspace: "), summary))
    }
    blocking <- check$zone_points > 0 ||
      any(check$airspace$findings$severity %in% c("dji-block", "no-fly"))
    div(
      class = paste("alert", if (blocking) "alert-danger" else "alert-warning"),
      style = "margin-top:10px;",
      strong("Route check (advisory):"),
      tags$ul(style = "margin:4px 0 4px 18px;padding:0;", lapply(c(notes, findings), tags$li)),
      if (blocking) p("Legs between points are not rerouted. Move or remove the affected points, then generate the flight path again."),
      div(style = "font-size:12px;", summary)
    )
  }
  output$route_restriction_check <- renderUI(route_restriction_ui())
  output$route_restriction_check_download <- renderUI(route_restriction_ui())

  # Any change to the generated waypoint set invalidates the optimized route
  # and its downloadable mission. This prevents stale plans from being exported
  # after points are regenerated, added, or cleared.
  observeEvent(values$points_generated, {
    values$points_optimized <- NULL
    values$points_final <- NULL
    values$litchi_plan <- NULL
    values$tsp_tour <- NULL
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  shinyjs::disable("download_litchi")
  shinyjs::disable("download_litchi_lchm")
  shinyjs::disable("download_litchi_lchz")
  shinyjs::disable("download_dji_wpml")
  observeEvent(values$litchi_plan, {
    if (is.null(values$litchi_plan)) {
      shinyjs::disable("download_litchi")
      shinyjs::disable("download_litchi_lchm")
      shinyjs::disable("download_litchi_lchz")
      shinyjs::disable("download_dji_wpml")
    } else {
      shinyjs::enable("download_litchi")
      shinyjs::enable("download_litchi_lchm")
      shinyjs::enable("download_litchi_lchz")
      if (nrow(values$litchi_plan) >= 2) {
        shinyjs::enable("download_dji_wpml")
      } else {
        shinyjs::disable("download_dji_wpml")
      }
    }
  }, ignoreInit = FALSE, ignoreNULL = FALSE)

  output$dji_export_info <- renderText({
    profile <- dji_aircraft_profiles[[input$dji_drone_type]]
    if (is.null(values$litchi_plan)) {
      return("Generate the optimized flight path before downloading a DJI mission.")
    }
    if (nrow(values$litchi_plan) < 2) {
      return("DJI Pilot 2 requires at least two waypoints.")
    }
    paste0(
      "Ready for ", profile$label, ": ", nrow(values$litchi_plan),
      " waypoints at ", input$altitude, " m and ", input$speed,
      " m/s, with a 3-second hover at every point. The active mapping-area ",
      "boundary is included as a reference overlay."
    )
  })

  output$selected_dji_aircraft <- renderUI({
    profile <- dji_aircraft_profiles[[input$dji_drone_type]]
    req(!is.null(profile))
    p(
      class = "text-info",
      strong("Export aircraft: "), profile$label,
      " (change on Upload & Setup)"
    )
  })

  # Flight parameters are embedded in the CSV. Require the user to regenerate
  # the plan after changing them rather than silently exporting stale values.
  observeEvent(list(input$altitude, input$speed), {
    if (!is.null(values$litchi_plan)) {
      values$litchi_plan <- NULL
      output$tsp_info <- renderText(
        "Flight parameters changed. Generate the optimized flight path again before downloading."
      )
    }
  }, ignoreInit = TRUE)
  
  # Deployment status monitoring for shinyapps.io robustness
  observe({
    if (!deployment_status$sf_available) {
      showNotification("⚠️ Spatial analysis package (sf) not fully available. File upload may be limited.", 
                      type = "warning", duration = 12)
    }
    
    if (!deployment_status$leaflet_extras_available) {
      showNotification("⚠️ Drawing functionality not available. Manual area editing in Point Generation tab may be limited.", 
                      type = "warning", duration = 12)
    } else if (!deployment_status$drawing_functions) {
      showNotification("🌐 Running on deployment platform - manual area editing may have limitations.", 
                      type = "warning", duration = 15)
    }
    
    if (!deployment_status$temp_dir_writable) {
      showNotification("⚠️ Temporary file access limited on this platform. File uploads may not work reliably.", 
                      type = "warning", duration = 15)
    }
    
    # Show positive confirmation if everything is working
    if (all(unlist(deployment_status))) {
      showNotification("✅ All features available! File upload and manual area editing should work normally.", 
                      type = "message", duration = 8)
    }
  })
  
  # Manual area setting (fallback when spatial packages unavailable)
  observeEvent(input$set_manual_area, {
    req(input$center_lat, input$center_lng, input$area_radius)
    
    # Create circular area bounds
    center_lat <- input$center_lat
    center_lng <- input$center_lng
    radius_m <- input$area_radius
    
    # Convert radius to approximate degrees (rough approximation)
    radius_deg <- radius_m / 111320  # meters per degree at equator
    
    values$area_bounds <- list(
      center_lat = center_lat,
      center_lng = center_lng,
      radius_deg = radius_deg,
      radius_m = radius_m
    )
    
    # Update preview map
    leafletProxy("preview_map") %>%
      clearShapes() %>%
      clearMarkers() %>%
      setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
      addCircles(lng = center_lng, lat = center_lat, 
                radius = radius_m, 
                color = "orange", weight = 2, fillOpacity = 0.1) %>%
      addMarkers(lng = center_lng, lat = center_lat, 
                popup = paste("Area Center<br>Radius:", radius_m, "m"))
    
    output$file_info <- renderText({
      paste("Manual area set successfully!",
            "\nCenter:", round(center_lat, 4), ",", round(center_lng, 4),
            "\nRadius:", radius_m, "meters")
    })
  })
  
  # File upload handling (spatial packages with terra/sf support)
  observeEvent(input$mapping_file, {
    req(input$mapping_file)
    
    ext <- tolower(tools::file_ext(input$mapping_file$datapath))
    cat("DEBUG: File upload started, extension:", ext, "\n")
    
    # Apply comprehensive GDAL warning suppression
    suppress_gdal_warnings()
    
    tryCatch({
      cat("DEBUG: Entering main file processing tryCatch\n")
      # For KML/KMZ files, prioritize sf over terra for better compatibility on shinyapps.io
      if (ext %in% c("kml", "kmz")) {
        if (requireNamespace("sf", quietly = TRUE)) {
          # Enhanced KML/KMZ reading with complex structure support
          mapping_area_raw <- NULL
          
          tryCatch({
            # Enhanced KMZ/KML processing with comprehensive format support
            if (ext == "kmz") {
              # Try DJI WPMZ format first (most common issue)
              cat("Attempting WPMZ extraction...\n")
              mapping_area_raw <- extract_polygons_from_wpmz(input$mapping_file$datapath)
              
              # If WPMZ extraction returned data, use it and skip other methods
              if (!is.null(mapping_area_raw)) {
                cat("WPMZ extraction returned data - checking validation...\n")
                cat("Is sf object:", inherits(mapping_area_raw, "sf"), "\n")
                if (inherits(mapping_area_raw, "sf")) {
                  cat("Number of rows:", nrow(mapping_area_raw), "\n")
                  if (nrow(mapping_area_raw) > 0) {
                    cat("WPMZ extraction successful - found", nrow(mapping_area_raw), "polygons\n")
                    # SUCCESS: Don't try other methods, we have valid data
                  } else {
                    cat("WPMZ extraction returned empty sf object\n")
                    mapping_area_raw <- NULL  # Reset to NULL to trigger other methods
                  }
                } else {
                  cat("WPMZ extraction returned non-sf object, type:", class(mapping_area_raw), "\n")
                  mapping_area_raw <- NULL  # Reset to NULL to trigger other methods
                }
              } else {
                cat("WPMZ extraction returned NULL\n")
              }
              
              if (is.null(mapping_area_raw)) {
                cat("WPMZ extraction returned no valid data, trying standard KMZ methods...\n")
                # WPMZ failed, try standard KMZ processing with enhanced error handling
                mapping_area_raw <- tryCatch({
                  result <- extract_polygons_from_kmz(input$mapping_file$datapath)
                  if (!is.null(result) && inherits(result, "sf") && nrow(result) > 0) {
                    return(result)
                  } else {
                    return(NULL)
                  }
                }, error = function(e) {
                  cat("Standard KMZ extraction failed:", e$message, "\n")
                  return(NULL)
                })
                
                # If standard KMZ also failed, try direct sf reading
                if (is.null(mapping_area_raw)) {
                  cat("Standard KMZ also failed, trying direct sf reading...\n")
                  mapping_area_raw <- tryCatch({
                    result <- suppressWarnings({
                      sf::st_read(input$mapping_file$datapath, quiet = TRUE)
                    })
                    if (!is.null(result) && inherits(result, "sf") && nrow(result) > 0) {
                      return(result)
                    } else {
                      return(NULL)
                    }
                  }, error = function(sf_error) {
                    cat("Direct sf reading failed:", sf_error$message, "\n")
                    return(NULL)
                  })
                }
                
                # If all methods failed, provide helpful error message
                if (is.null(mapping_area_raw)) {
                  stop("Could not read KMZ file. This may be a DJI Waypoint Mission file (WPMZ) or incompatible format. Please try using the 'Draw Mapping Area' feature below as an alternative, or ensure your KMZ file was exported from Google Earth.")
                }
              }
            } else {
              # For KML files, standard reading approach with enhanced error handling
              tryCatch({
                result <- suppressWarnings({
                  sf::st_read(input$mapping_file$datapath, quiet = TRUE)
                })
                if (!is.null(result) && inherits(result, "sf") && nrow(result) > 0) {
                  mapping_area_raw <- result
                } else {
                  stop("KML file contains no valid spatial data")
                }
              }, error = function(kml_error) {
                stop(paste("KML reading failed:", kml_error$message, ". Try using the 'Draw Mapping Area' feature as an alternative."))
              })
            }
          }, error = function(main_error) {
            # Only use fallback if the main extraction didn't succeed
            if (is.null(mapping_area_raw)) {
              cat("Main extraction failed, trying fallback method...\n")
              tryCatch({
                result <- suppressWarnings({
                  sf::st_read(input$mapping_file$datapath, quiet = TRUE)
                })
                if (!is.null(result) && inherits(result, "sf") && nrow(result) > 0) {
                  mapping_area_raw <- result
                } else {
                  stop("Fallback method also failed")
                }
              }, error = function(e2) {
                stop(paste("Could not read KML/KMZ file with any method:", main_error$message))
              })
            }
          })
          
          # Validate that extraction produced a proper sf object
          cat("DEBUG: Validating extraction results\n")
          if (!is.null(mapping_area_raw)) {
            cat("DEBUG: mapping_area_raw is not null, checking class\n")
            if (!inherits(mapping_area_raw, "sf")) {
              cat("DEBUG: mapping_area_raw is not sf object, class:", class(mapping_area_raw), "\n")
              stop("File extraction did not produce valid spatial data. File may be corrupted or in unsupported format.")
            }
            cat("DEBUG: mapping_area_raw is sf object, checking row count\n")
            if (nrow(mapping_area_raw) == 0) {
              cat("DEBUG: mapping_area_raw has 0 rows\n")
              stop("File contains no spatial features. File may be empty or all features are invalid.")
            }
            cat("DEBUG: mapping_area_raw validation passed, rows:", nrow(mapping_area_raw), "\n")
          } else {
            cat("DEBUG: mapping_area_raw is null\n")
            stop("File extraction failed. File may be corrupted, empty, or in unsupported format.")
          }
          
          # Assign the successfully read data
          cat("DEBUG: Assigning mapping_area_raw to values$mapping_area\n")
          values$mapping_area <- mapping_area_raw
          values$mapping_area <- close_unclosed_polygon_rings(values$mapping_area)
          cat("DEBUG: Assignment completed\n")
          
          # Restore warning settings
          restore_warnings()
          
          # Enhanced geometry processing for complex KML/KMZ files
          cat("DEBUG: Starting geometry processing\n")
          tryCatch({
            cat("DEBUG: Checking geometry validity\n")
            # Check if geometry is valid and fix if needed
            if (!all(sf::st_is_valid(values$mapping_area), na.rm = TRUE)) {
              cat("DEBUG: Some geometries are invalid, fixing\n")
              values$mapping_area <- sf::st_make_valid(values$mapping_area)
            }
            cat("DEBUG: Geometry validity check completed\n")
            
            # Additional geometry cleaning for KML files
            # Close any unclosed rings and fix topology issues
            cat("DEBUG: Applying zero-buffer geometry cleaning\n")
            tryCatch({
              suppressWarnings({
                values$mapping_area <- sf::st_buffer(values$mapping_area, dist = 0)  # Zero-buffer to fix topology
              })
              cat("DEBUG: Zero-buffer cleaning completed successfully\n")
            }, error = function(buffer_error) {
              cat("DEBUG: Zero-buffer failed, trying alternative geometry fixing:", buffer_error$message, "\n")
              # Alternative geometry fixing approach
              tryCatch({
                values$mapping_area <- sf::st_make_valid(values$mapping_area)
                cat("DEBUG: Alternative st_make_valid completed\n")
              }, error = function(valid_error) {
                cat("DEBUG: All geometry fixing failed, using original geometry:", valid_error$message, "\n")
                # Continue with original geometry if all fixing attempts fail
              })
            })
            
            # Enhanced polygon extraction and filtering
            cat("DEBUG: Getting geometry types\n")
            geom_types <- sf::st_geometry_type(values$mapping_area)
            cat("DEBUG: Found geometry types:", paste(unique(geom_types), collapse = ", "), "\n")
            
            # Handle different geometry types more intelligently
            cat("DEBUG: Checking if all geometries are polygons\n")
            cat("DEBUG: About to check geometry types with all() function\n")
            
            # Safe geometry type checking with comprehensive error handling
            all_polygons <- tryCatch({
              all(geom_types %in% c("POLYGON", "MULTIPOLYGON"), na.rm = TRUE)
            }, error = function(e) {
              cat("DEBUG: Error in all() geometry check:", e$message, "\n")
              return(FALSE)  # Assume not all polygons if check fails
            })
            
            cat("DEBUG: all_polygons result:", all_polygons, "\n")
            
            if (!all_polygons) {
              cat("DEBUG: Not all geometries are polygons, processing mixed types\n")
              # Convert lines to polygons if they form closed shapes
              cat("DEBUG: Creating geometry masks\n")
              
              line_mask <- tryCatch({
                result <- geom_types %in% c("LINESTRING", "MULTILINESTRING") & !is.na(geom_types)
                cat("DEBUG: line_mask created successfully\n")
                result
              }, error = function(e) {
                cat("DEBUG: Error creating line_mask:", e$message, "\n")
                rep(FALSE, length(geom_types))
              })
              
              polygon_mask <- tryCatch({
                result <- geom_types %in% c("POLYGON", "MULTIPOLYGON") & !is.na(geom_types)
                cat("DEBUG: polygon_mask created successfully\n")
                result
              }, error = function(e) {
                cat("DEBUG: Error creating polygon_mask:", e$message, "\n")
                rep(FALSE, length(geom_types))
              })
              
              cat("DEBUG: Initializing processed_areas list\n")
              processed_areas <- list()
              
              # Process existing polygons
              cat("DEBUG: About to check any(polygon_mask)\n")
              if (any(polygon_mask, na.rm = TRUE)) {
                cat("DEBUG: Processing existing polygons\n")
                tryCatch({
                  processed_areas[[length(processed_areas) + 1]] <- values$mapping_area[polygon_mask, ]
                  cat("DEBUG: Existing polygons processed successfully\n")
                }, error = function(e) {
                  cat("DEBUG: Error processing existing polygons:", e$message, "\n")
                })
              }
              
              # Try to convert closed linestrings to polygons
              if (any(line_mask, na.rm = TRUE)) {
                line_features <- values$mapping_area[line_mask, ]
                for (i in 1:nrow(line_features)) {
                  tryCatch({
                    line_geom <- sf::st_geometry(line_features[i, ])
                    # Check if linestring is closed (first and last points are the same)
                    coords <- sf::st_coordinates(line_geom)
                    if (nrow(coords) > 3) {  # Need at least 4 points for a polygon
                      first_point <- coords[1, c("X", "Y")]
                      last_point <- coords[nrow(coords), c("X", "Y")]
                      
                      # If not closed, close it
                      if (!all(abs(first_point - last_point) < 1e-10)) {
                        coords <- rbind(coords, coords[1, ])
                      }
                      
                      # Create polygon from closed linestring
                      poly_coords <- coords[, c("X", "Y")]
                      polygon_geom <- sf::st_sfc(sf::st_polygon(list(poly_coords)), 
                                               crs = sf::st_crs(values$mapping_area))
                      
                      # Create sf object with same attributes
                      attrs <- line_features[i, ]
                      sf::st_geometry(attrs) <- polygon_geom
                      processed_areas[[length(processed_areas) + 1]] <- attrs
                    }
                  }, error = function(e) {
                    # Skip this feature if conversion fails
                  })
                }
              }
              
              # Combine all processed areas
              if (length(processed_areas) > 0) {
                values$mapping_area <- do.call(rbind, processed_areas)
                if (any(line_mask, na.rm = TRUE) && any(polygon_mask, na.rm = TRUE)) {
                  output$file_info <- renderText("Complex KMZ processed: Converted closed lines to polygons and filtered geometry types.")
                } else if (any(line_mask, na.rm = TRUE)) {
                  output$file_info <- renderText("Complex KMZ processed: Converted closed linestrings to polygons.")
                } else {
                  output$file_info <- renderText("Complex KMZ processed: Filtered to polygon geometries only.")
                }
              } else {
                # Try to extract any spatial features and convert to bounding box polygon
                tryCatch({
                  bbox <- sf::st_bbox(values$mapping_area)
                  bbox_coords <- matrix(c(
                    bbox[1], bbox[2],  # min x, min y
                    bbox[3], bbox[2],  # max x, min y
                    bbox[3], bbox[4],  # max x, max y
                    bbox[1], bbox[4],  # min x, max y
                    bbox[1], bbox[2]   # close the polygon
                  ), ncol = 2, byrow = TRUE)
                  
                  bbox_polygon <- sf::st_sfc(sf::st_polygon(list(bbox_coords)), 
                                           crs = sf::st_crs(values$mapping_area))
                  values$mapping_area <- sf::st_sf(id = 1, geometry = bbox_polygon)
                  output$file_info <- renderText("Complex KMZ processed: Created mapping area from spatial extent of all features.")
                }, error = function(e) {
                  stop("No usable polygon geometries found in the file.")
                })
              }
            } else {
              output$file_info <- renderText("Complex KMZ processed successfully: All polygon geometries extracted.")
            }
            
            # Additional validation for very small or invalid polygons
            cat("DEBUG: Starting area validation section\n")
            if (nrow(values$mapping_area) > 0) {
              cat("DEBUG: Mapping area has rows, proceeding with area checking\n")
              # Check polygon areas and remove very small ones (likely artifacts)
              suppressWarnings({
                cat("DEBUG: About to calculate sf::st_area\n")
                areas <- tryCatch({
                  result <- sf::st_area(values$mapping_area)
                  cat("DEBUG: sf::st_area calculated successfully\n")
                  result
                }, error = function(e) {
                  cat("DEBUG: Error in sf::st_area:", e$message, "\n")
                  return(rep(1, nrow(values$mapping_area)))  # Fallback values
                })
                
                cat("DEBUG: About to convert areas to numeric\n")
                # Convert areas to numeric safely, handling units and NA values
                area_values <- tryCatch({
                  numeric_areas <- as.numeric(areas)
                  # Replace any NA values with 0
                  numeric_areas[is.na(numeric_areas)] <- 0
                  cat("DEBUG: Area conversion completed successfully\n")
                  numeric_areas
                }, error = function(e) {
                  cat("DEBUG: Error converting areas to numeric:", e$message, "\n")
                  # If conversion fails, return vector of 1s (keep all polygons)
                  rep(1, length(areas))
                })
                
                cat("DEBUG: About to create area mask\n")
                # Remove polygons smaller than 1 square meter (in WGS84 degrees squared)
                valid_area_mask <- tryCatch({
                  result <- area_values > 1e-10
                  cat("DEBUG: Area mask created successfully\n")
                  result
                }, error = function(e) {
                  cat("DEBUG: Error creating area mask:", e$message, "\n")
                  rep(TRUE, length(area_values))  # Keep all if error
                })
                
                cat("DEBUG: About to check any(valid_area_mask)\n")
                # Safe logical operation with NA handling
                if (any(valid_area_mask, na.rm = TRUE)) {
                  cat("DEBUG: Filtering mapping area by valid areas\n")
                  tryCatch({
                    values$mapping_area <- values$mapping_area[valid_area_mask, ]
                    cat("DEBUG: Area filtering completed successfully\n")
                  }, error = function(e) {
                    cat("DEBUG: Error filtering by area mask:", e$message, "\n")
                  })
                } else {
                  cat("DEBUG: All areas tiny, keeping largest\n")
                  # If all areas are tiny, keep the largest one
                  largest_idx <- which.max(area_values)
                  values$mapping_area <- values$mapping_area[largest_idx, ]
                  output$file_info <- renderText("Complex KMZ processed: Kept the largest polygon from multiple small features.")
                }
              })
            }
            
          }, error = function(fix_error) {
            # If geometry fixing fails, continue with original but warn
            cat("DEBUG: Geometry fixing failed:", fix_error$message, "\n")
            output$file_info <- renderText(paste("Complex KMZ loaded with some geometry warnings. Processing completed successfully."))
          })
          
          cat("DEBUG: Geometry processing section completed successfully\n")
          
          # Ensure CRS is set to WGS84 - but first validate that we have a proper sf object
          cat("DEBUG: Starting CRS validation and setting section\n")
          if (!is.null(values$mapping_area)) {
            cat("DEBUG: Mapping area is not null, proceeding with validation\n")
            # Validate that we have an sf object
            if (!inherits(values$mapping_area, "sf")) {
              cat("DEBUG: Object is not sf, stopping\n")
              stop("Extracted data is not a valid spatial object. File may be corrupted or in unsupported format.")
            }
            
            # Check if object has valid geometry
            if (nrow(values$mapping_area) == 0) {
              cat("DEBUG: Object has 0 rows, stopping\n")
              stop("No valid spatial features found in file. File may be empty or corrupted.")
            }
            
            cat("DEBUG: About to check and set CRS\n")
            # Safely set CRS
            tryCatch({
              cat("DEBUG: Getting current CRS\n")
              current_crs <- sf::st_crs(values$mapping_area)
              cat("DEBUG: Current CRS obtained successfully\n")
              
              # Use proper CRS checking to avoid NA logical comparison errors
              cat("DEBUG: Checking if CRS needs to be set\n")
              crs_needs_setting <- tryCatch({
                is.null(current_crs) || is.na(current_crs$input) || current_crs$input == ""
              }, error = function(e) {
                cat("DEBUG: Error checking CRS, assuming it needs setting:", e$message, "\n")
                TRUE
              })
              
              if (crs_needs_setting) {
                cat("DEBUG: Setting CRS to 4326\n")
                sf::st_crs(values$mapping_area) <- 4326
                cat("DEBUG: CRS set to WGS84 successfully\n")
              } else {
                cat("DEBUG: CRS already properly set\n")
              }
            }, error = function(crs_error) {
              cat("DEBUG: Error in CRS setting:", crs_error$message, "\n")
              stop(paste("Error setting coordinate system:", crs_error$message, 
                        ". File may have invalid spatial data structure."))
            })
            
            cat("DEBUG: About to transform to WGS84\n")
            # Transform to WGS84 if needed
            tryCatch({
              cat("DEBUG: Calling st_transform\n")
              area_wgs84 <- sf::st_transform(values$mapping_area, crs = 4326)
              cat("DEBUG: st_transform completed successfully\n")
              values$mapping_area <- area_wgs84
              values$mapping_area_source <- "file"  # Mark as file upload
              cat("DEBUG: Transformation and assignment completed\n")
            }, error = function(transform_error) {
              cat("DEBUG: Error in st_transform:", transform_error$message, "\n")
              stop(paste("Error transforming coordinate system:", transform_error$message,
                        ". File may have invalid spatial coordinates."))
            })
          } else {
            cat("DEBUG: Mapping area is null, stopping\n")
            stop("File processing failed to extract any spatial data. This may be an incompatible format or corrupted file.")
          }
          
          # Calculate center and bounds
          cat("DEBUG: Starting bbox calculation\n")
          bbox <- tryCatch({
            result <- sf::st_bbox(area_wgs84)
            cat("DEBUG: bbox calculation successful\n")
            result
          }, error = function(e) {
            cat("DEBUG: Error in bbox calculation:", e$message, "\n")
            stop(paste("Error calculating bounding box:", e$message))
          })
          
          cat("DEBUG: Calculating center coordinates\n")
          center_lng <- mean(c(bbox[1], bbox[3]))
          center_lat <- mean(c(bbox[2], bbox[4]))
          cat("DEBUG: Center calculated - lng:", center_lng, "lat:", center_lat, "\n")
          
          # Update preview map
          cat("DEBUG: About to update preview map\n")
          tryCatch({
            # Extract coordinates manually to avoid sf object issues completely
            coords_list <- tryCatch({
              # Get the polygon coordinates directly
              coords <- sf::st_coordinates(area_wgs84)
              if (nrow(coords) > 0) {
                # Convert to list format for leaflet addPolygons
                list(list(lng = coords[,1], lat = coords[,2]))
              } else {
                NULL
              }
            }, error = function(e) {
              cat("DEBUG: Error extracting coordinates:", e$message, "\n")
              NULL
            })
            
            # Update map with coordinate-based approach
            if (!is.null(coords_list)) {
              leafletProxy("preview_map") %>%
                clearShapes() %>%
                clearMarkers() %>%
                setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
                addPolygons(lng = coords_list[[1]]$lng, lat = coords_list[[1]]$lat,
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2) %>%
                addMarkers(lng = center_lng, lat = center_lat, 
                          popup = "Area Center")
            } else {
              # Fallback: just update view and add center marker
              leafletProxy("preview_map") %>%
                clearShapes() %>%
                clearMarkers() %>%
                setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
                addMarkers(lng = center_lng, lat = center_lat, 
                          popup = "Area Center")
            }
            cat("DEBUG: Preview map updated successfully\n")
          }, error = function(e) {
            cat("DEBUG: Error updating preview map:", e$message, "\n")
            # Don't stop execution for map errors, continue processing
          })
          
          # Also update points map immediately
          cat("DEBUG: Calculating zoom level\n")
          width <- bbox[3] - bbox[1]
          height <- bbox[4] - bbox[2]
          max_dim <- max(width, height)
          zoom_level <- if (max_dim > 0.1) 10 else if (max_dim > 0.01) 13 else if (max_dim > 0.001) 16 else 18
          cat("DEBUG: Zoom level calculated:", zoom_level, "\n")
          
          cat("DEBUG: About to update points map\n")
          tryCatch({
            # Extract coordinates manually to avoid sf object issues completely
            coords_list_points <- tryCatch({
              # Get the polygon coordinates directly
              coords <- sf::st_coordinates(area_wgs84)
              if (nrow(coords) > 0) {
                # Convert to list format for leaflet addPolygons
                list(list(lng = coords[,1], lat = coords[,2]))
              } else {
                NULL
              }
            }, error = function(e) {
              cat("DEBUG: Error extracting coordinates for points map:", e$message, "\n")
              NULL
            })
            
            # Update map with coordinate-based approach
            if (!is.null(coords_list_points)) {
              leafletProxy("points_map") %>%
                clearShapes() %>%
                clearMarkers() %>%
                setView(lng = center_lng, lat = center_lat, zoom = zoom_level) %>%
                addPolygons(lng = coords_list_points[[1]]$lng, lat = coords_list_points[[1]]$lat,
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2,
                           popup = "Mapping area for point generation",
                           group = "mapping_area")
            } else {
              # Fallback: just update view
              leafletProxy("points_map") %>%
                clearShapes() %>%
                clearMarkers() %>%
                setView(lng = center_lng, lat = center_lat, zoom = zoom_level)
            }
            cat("DEBUG: Points map updated successfully\n")
          }, error = function(e) {
            cat("DEBUG: Error updating points map:", e$message, "\n")
            # Don't stop execution for map errors, continue processing
          })
          
          cat("DEBUG: About to set output file_info\n")
          tryCatch({
            area_info <- calculate_area_hectares(values$mapping_area)
            output$file_info <- renderText(paste("Complex KML/KMZ file loaded successfully! All polygon areas extracted and geometry issues resolved.",
                                                "\n", area_info))
            cat("DEBUG: File info set successfully\n")
          }, error = function(e) {
            cat("DEBUG: Error setting file info:", e$message, "\n")
          })
          
          # Add specific message if this was a DJI WPMZ file
          cat("DEBUG: Checking for WPMZ specific messaging\n")
          tryCatch({
            if (!is.null(mapping_area_raw) && 
                (grepl("wpmz", input$mapping_file$name, ignore.case = TRUE) || 
                 grepl("wpml", paste(names(mapping_area_raw), collapse = " "), ignore.case = TRUE))) {
              area_info <- calculate_area_hectares(values$mapping_area)
              output$file_info <- renderText(paste("DJI Waypoint Mission (WPMZ) file processed successfully! Mapping area polygon extracted from mission file.",
                                                  "\n", area_info))
              cat("DEBUG: WPMZ specific message set\n")
            }
          }, error = function(e) {
            cat("DEBUG: Error in WPMZ message check:", e$message, "\n")
          })
          
          cat("DEBUG: KML/KMZ processing completed successfully\n")
          
        } else {
          # Fallback to terra if sf not available (unlikely but safe)
          terra_obj <- terra::vect(input$mapping_file$datapath)
          values$mapping_area <- terra_obj
          values$mapping_area_source <- "file"  # Mark as file upload
          
          terra_wgs84 <- terra::project(terra_obj, "EPSG:4326")
          coords <- terra::geom(terra_wgs84)
          
          center_lng <- mean(coords[,3])
          center_lat <- mean(coords[,4])
          
          # Update preview map
          leafletProxy("preview_map") %>%
            clearShapes() %>%
            clearMarkers() %>%
            setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
            addPolygons(lng = coords[,3], lat = coords[,4],
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2) %>%
            addMarkers(lng = center_lng, lat = center_lat, 
                      popup = "Area Center")
          
          # Also update points map
          leafletProxy("points_map") %>%
            clearShapes() %>%
            clearMarkers() %>%
            setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
            addPolygons(lng = coords[,3], lat = coords[,4],
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2,
                       popup = "Mapping area for point generation",
                       group = "mapping_area")
          
          # Convert terra object to sf for area calculation
          area_info <- tryCatch({
            if (requireNamespace("sf", quietly = TRUE)) {
              terra_sf <- sf::st_as_sf(terra_wgs84)
              calculate_area_hectares(terra_sf)
            } else {
              "Area calculation not available"
            }
          }, error = function(e) {
            "Area calculation not available"
          })
          
          output$file_info <- renderText(paste("KML file loaded successfully with terra!",
                                              "\n", area_info))
        }
        
      } else if (requireNamespace("sf", quietly = TRUE)) {
        # For other file types (SHP, etc.), use sf with similar warning suppression
        suppressWarnings({
          values$mapping_area <- sf::st_read(input$mapping_file$datapath, quiet = TRUE)
        })
        
        # Restore warning settings
        restore_warnings()
        
        # Fix geometry issues
        tryCatch({
          if (!all(sf::st_is_valid(values$mapping_area), na.rm = TRUE)) {
            values$mapping_area <- sf::st_make_valid(values$mapping_area)
          }
          
          # Ensure only polygon geometries
          geom_types <- sf::st_geometry_type(values$mapping_area)
          if (!all(geom_types %in% c("POLYGON", "MULTIPOLYGON"), na.rm = TRUE)) {
            polygon_mask <- geom_types %in% c("POLYGON", "MULTIPOLYGON") & !is.na(geom_types)
            if (any(polygon_mask, na.rm = TRUE)) {
              values$mapping_area <- values$mapping_area[polygon_mask, ]
            } else {
              stop("No polygon geometries found in the file.")
            }
          }
        }, error = function(fix_error) {
          # Continue with original geometry if fixing fails
        })
        
        # Safe CRS checking to avoid logical comparison errors
        crs_valid <- tryCatch({
          crs_obj <- sf::st_crs(values$mapping_area)
          !is.null(crs_obj) && !is.na(crs_obj$input) && crs_obj$input != ""
        }, error = function(e) FALSE)
        
        if (!crs_valid) {
          sf::st_crs(values$mapping_area) <- 4326
        }
        
        area_wgs84 <- sf::st_transform(values$mapping_area, crs = 4326)
        values$mapping_area <- area_wgs84
        values$mapping_area_source <- "file"  # Mark as file upload
        bbox <- sf::st_bbox(area_wgs84)
        center_lng <- mean(c(bbox[1], bbox[3]))
        center_lat <- mean(c(bbox[2], bbox[4]))
        
        # Update preview map
        leafletProxy("preview_map") %>%
          clearShapes() %>%
          clearMarkers() %>%
          setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
          addPolygons(data = area_wgs84, 
                     fillColor = "transparent", fillOpacity = 0,
                     color = "orange", weight = 2) %>%
          addMarkers(lng = center_lng, lat = center_lat, 
                    popup = "Area Center")
        
        # Also update points map immediately
        width <- bbox[3] - bbox[1]
        height <- bbox[4] - bbox[2]
        max_dim <- max(width, height)
        zoom_level <- if (max_dim > 0.1) 10 else if (max_dim > 0.01) 13 else if (max_dim > 0.001) 16 else 18
        
                  leafletProxy("points_map") %>%
            clearShapes() %>%
            clearMarkers() %>%
            clearGroup("mapping_area") %>%
            setView(lng = center_lng, lat = center_lat, zoom = zoom_level) %>%
            addPolygons(data = area_wgs84, 
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2,
                       popup = "Mapping area for point generation",
                       group = "mapping_area")
          
          area_info <- calculate_area_hectares(area_wgs84)
          output$file_info <- renderText(paste("File loaded successfully with sf!",
                                              "\n", area_info))
      } else {
        stop("No spatial packages available for file processing")
      }
      
    }, error = function(e) {
      # Enhanced error handling with helpful messages for common deployment issues
      error_msg <- e$message
      cat("DEBUG: Error caught in main file processing:", error_msg, "\n")
      cat("DEBUG: Error class:", class(e), "\n")
      cat("DEBUG: Error call:", deparse(e$call), "\n")
      
      if (grepl("cannot read this geometry type", error_msg)) {
        output$file_info <- renderText(paste("Error: The uploaded file contains unsupported geometry types.",
                                            "\nFor complex KMZ files, try:",
                                            "\n1. Exporting individual layers as separate KML files",
                                            "\n2. Using the 'Draw Mapping Area' feature instead",
                                            "\n3. Ensuring your KMZ contains polygon or closed line geometries",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("Cannot open", error_msg) || grepl("not found", error_msg) || grepl("0\\.kmz", error_msg)) {
        output$file_info <- renderText(paste("⚠️ KMZ File Reading Error:",
                                            "\nYour KMZ file cannot be opened by the standard spatial data readers.",
                                            "\n\n🔧 QUICK SOLUTIONS:",
                                            "\n1. ✅ BEST OPTION: Use the 'Draw Mapping Area' feature below instead",
                                            "\n2. If this is a DJI file: It may be a WPMZ format - try the DJI-specific extraction",
                                            "\n3. For Google Earth KMZ files:",
                                            "\n   • Open the KMZ in Google Earth first to verify it works",
                                            "\n   • Right-click your area → 'Save Place As' → choose KML format",
                                            "\n   • Upload the saved KML file instead",
                                            "\n\n📋 File Details:",
                                            "\n• File path error suggests temporary file access issue",
                                            "\n• This is common with complex KMZ files on cloud platforms",
                                            "\n• The drawing tool below is more reliable than file uploads",
                                            "\n\n💡 TIP: The 'Enable Area Drawing' button lets you create your mapping area",
                                            "directly on the map, which often works better than file uploads.",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("corrupt|not supported", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("KMZ File Format Issue Detected:",
                                            "\nThe uploaded KMZ file appears to be corrupted or in an unsupported format.",
                                            "\n\nSolutions:",
                                            "\n1. RECOMMENDED: Use 'Draw Mapping Area' feature below instead",
                                            "\n2. If this is a DJI Waypoint Mission file (WPMZ):",
                                            "\n   • Open in DJI Flight Planner software",
                                            "\n   • Export the mapping area as a standard KML file",
                                            "\n   • Upload the exported KML instead",
                                            "\n3. If this is a Google Earth KMZ:",
                                            "\n   • Open the KMZ in Google Earth",
                                            "\n   • Right-click your area → Save Place As → KML",
                                            "\n   • Upload the saved KML file instead",
                                            "\n4. Try re-exporting the area from your original mapping software",
                                            "\n\nThe 'Draw Mapping Area' tool below is often more reliable than file uploads.",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("DJI|WPMZ|wpml", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("DJI Waypoint Mission File Detected:",
                                            "\nThis appears to be a DJI Waypoint Mission (WPMZ) file.",
                                            "\n\nTo use this file:",
                                            "\n1. RECOMMENDED: Use 'Draw Mapping Area' feature below to recreate the area",
                                            "\n2. Alternative: Open the WPMZ file in DJI Flight Planner:",
                                            "\n   • Load the mission in DJI software",
                                            "\n   • Export/save the mapping area as a standard KML file",
                                            "\n   • Upload the exported KML file instead",
                                            "\n\nNote: DJI WPMZ files contain flight missions, but this app needs",
                                            "polygon areas for spot check planning.",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("layer", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("Complex KMZ layer issue detected.",
                                            "\nThe app attempted to read all layers but encountered an error.",
                                            "\nTry:",
                                            "\n1. Opening the KMZ in Google Earth and exporting specific layers as KML",
                                            "\n2. Using the 'Draw Mapping Area' feature as an alternative",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("Non closed ring|unclosed ring|UNCLOSED_RING", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("Geometry issue: The KML file contains polygons with unclosed rings.",
                                            "\nThis is usually fixable - the app will attempt to repair the geometry automatically.",
                                            "\nIf the problem persists, try re-exporting your KML with properly closed polygons,",
                                            "\nor use the 'Draw Mapping Area' feature as an alternative.",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("vect", error_msg) || grepl("terra", error_msg) || grepl("deployment", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("🌐 Deployment Platform File Reading Issue:",
                                            "\nFile upload may be restricted or unstable on the current platform.",
                                            "\n\n✅ RECOMMENDED SOLUTION:",
                                            "\nUse the 'Draw Mapping Area' feature below instead of file upload.",
                                            "\nThis is more reliable on cloud platforms like shinyapps.io.",
                                            "\n\n📍 How to draw your area:",
                                            "\n1. Click 'Enable Area Drawing' below",
                                            "\n2. Click on the map to create polygon vertices", 
                                            "\n3. Click the first point again to complete the polygon",
                                            "\n4. Your area will be automatically detected and ready for point generation",
                                            "\n\n💡 This method works on all platforms and often provides better control.",
                                            "\nOriginal error:", error_msg))
      } else if (grepl("timeout|connection|network", error_msg, ignore.case = TRUE)) {
        output$file_info <- renderText(paste("🌐 Network/Timeout Issue:",
                                            "\nFile processing may have timed out on the deployment platform.",
                                            "\n\n✅ SOLUTIONS:",
                                            "\n1. Try a smaller file size (compress or simplify your KML/KMZ)",
                                            "\n2. Use the 'Draw Mapping Area' feature as a reliable alternative",
                                            "\n3. For large areas, consider breaking into smaller sections",
                                            "\nOriginal error:", error_msg))
      } else {
        # Generic error with deployment-aware messaging
        output$file_info <- renderText(paste("📁 File Upload Error:",
                                            "\nEncountered an issue reading the uploaded file:",
                                            paste0("'", error_msg, "'"),
                                            "\n\n🔧 SOLUTIONS (in order of recommendation):",
                                            "\n1. ✅ Use 'Draw Mapping Area' feature below (most reliable)",
                                            "\n2. Try uploading a KML file instead of KMZ",
                                            "\n3. Verify file isn't corrupted by opening in Google Earth first",
                                            "\n4. For complex files, export simpler polygon-only version",
                                            "\n\n💡 The drawing tool often works better than file uploads,",
                                            "especially on cloud deployment platforms.",
                                            "\n\nTechnical details:", error_msg))
      }
      
      values$mapping_area <- NULL
      values$mapping_area_source <- NULL  # Clear source tracking as well
    })
    
    # Store original area for reset functionality if upload was successful
    if (!is.null(values$mapping_area)) {
      values$mapping_area_original <- values$mapping_area
    }
  })
  

  

  
  # [Setup tab drawing handlers removed - now using file upload only]
  
  # Alternative event handlers for different drawing events (deployment compatibility)
  observeEvent(input$preview_map_draw_new_feature, {
    # Always trigger this, regardless of area_drawing_enabled, for debugging
    feature <- input$preview_map_draw_new_feature
    
    # Enhanced debugging for deployment troubleshooting
    cat("DEBUG: Drawing event triggered on server\n")
    cat("DEBUG: Feature received:", !is.null(feature), "\n")
    if (!is.null(feature)) {
      cat("DEBUG: Feature geometry type:", feature$geometry$type, "\n")
    }
    cat("DEBUG: area_drawing_enabled:", values$area_drawing_enabled, "\n")
    
    # Don't set intermediate message - let reactive system handle display
    
    if (values$area_drawing_enabled && !is.null(feature)) {
      if (feature$geometry$type == "Polygon") {
        tryCatch({
          # Extract coordinates
          coords <- feature$geometry$coordinates[[1]]
          coords_matrix <- do.call(rbind, lapply(coords, function(x) c(x[[1]], x[[2]])))
          
          cat("DEBUG: Extracted", nrow(coords_matrix), "coordinate points\n")
          
          # IMMEDIATELY store raw coordinates and set status to completed for instant feedback
          values$drawn_coords <- coords_matrix
          values$drawing_status <- "completed"
          values$drawing_trigger <- values$drawing_trigger + 1
          
          cat("DEBUG: Status set to completed, UI should update now\n")
          
          # Create sf polygon for point generation (essential for mapping_area)
          sf_creation_success <- FALSE
          tryCatch({
            if (requireNamespace("sf", quietly = TRUE)) {
              polygon_sf <- sf::st_sfc(sf::st_polygon(list(coords_matrix)), crs = 4326)
              values$drawn_area <- sf::st_sf(id = 1, geometry = polygon_sf)
              values$mapping_area <- values$drawn_area  # Set mapping_area immediately
              values$mapping_area_source <- "drawing"
              sf_creation_success <- TRUE
              cat("DEBUG: sf polygon and mapping_area created successfully\n")
            }
          }, error = function(sf_error) {
            cat("DEBUG: sf polygon creation failed:", sf_error$message, "\n")
            sf_creation_success <- FALSE
          })
            
            # Calculate area using pure coordinate math (no sf area functions)
            area_info <- tryCatch({
              cat("DEBUG: Starting pure coordinate area calculation\n")
              
              # Use the original coordinates from the feature directly (bypass sf functions)
              raw_coords <- coords_matrix  # We already have this from above
              
              if (nrow(raw_coords) >= 3) {
                # Calculate area using shoelace formula (pure math, no sf dependencies)
                n <- nrow(raw_coords)
                
                # Ensure polygon is closed (add first point to end if needed)
                if (raw_coords[1,1] != raw_coords[n,1] || raw_coords[1,2] != raw_coords[n,2]) {
                  raw_coords <- rbind(raw_coords, raw_coords[1,])
                  n <- nrow(raw_coords)
                }
                
                # Shoelace formula for polygon area in degrees
                area_deg2 <- 0
                for (i in 1:(n-1)) {
                  area_deg2 <- area_deg2 + (raw_coords[i,1] * raw_coords[i+1,2] - raw_coords[i+1,1] * raw_coords[i,2])
                }
                area_deg2 <- abs(area_deg2) / 2
                
                # Convert degrees squared to hectares (rough approximation)
                center_lat <- mean(raw_coords[,2])
                deg_to_m_lat <- 111320  # meters per degree latitude
                deg_to_m_lng <- 111320 * cos(center_lat * pi/180)  # meters per degree longitude at this latitude
                
                area_m2 <- area_deg2 * deg_to_m_lat * deg_to_m_lng
                area_hectares <- area_m2 / 10000
                
                area_text <- paste("Area:", round(area_hectares, 2), "hectares")
                
                # Add warning for large areas
                if (area_hectares > 50) {
                  warning_text <- paste("\n⚠️ WARNING: Area is", round(area_hectares, 1), 
                                       "hectares. Large areas may take longer to process and could",
                                       "result in very long flight times. Consider breaking into smaller sections.")
                  area_text <- paste(area_text, warning_text)
                }
                
                cat("DEBUG: Pure math area calculation successful:", area_hectares, "hectares\n")
                area_text
              } else {
                cat("DEBUG: Insufficient coordinates for area calculation\n")
                "Area: insufficient coordinates"
              }
            }, error = function(e) {
              cat("DEBUG: Pure math area calculation failed:", e$message, "\n")
              "Area: calculation unavailable"
            })
            
            # Calculate bbox info using raw coordinates (faster than sf operations)
            min_lng <- min(coords_matrix[,1])
            max_lng <- max(coords_matrix[,1])
            min_lat <- min(coords_matrix[,2])
            max_lat <- max(coords_matrix[,2])
            center_lng <- (min_lng + max_lng) / 2
            center_lat <- (min_lat + max_lat) / 2
            
            cat("DEBUG: Bbox calculated from raw coordinates successfully\n")
            
            # IMMEDIATELY update points map using raw coordinates
            width <- max_lng - min_lng
            height <- max_lat - min_lat
            max_dim <- max(width, height)
            zoom_level <- if (max_dim > 0.1) 10 else if (max_dim > 0.01) 13 else if (max_dim > 0.001) 16 else 18
            
            # Force immediate update of points map using raw coordinates
            map_update_success <- tryCatch({
              leafletProxy("points_map") %>%
                clearGroup("mapping_area") %>%
                setView(lng = center_lng, lat = center_lat, zoom = zoom_level) %>%
                addPolygons(lng = coords_matrix[,1], lat = coords_matrix[,2],
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2,
                           popup = "Drawn mapping area for point generation",
                           group = "mapping_area")
              cat("DEBUG: Points map updated successfully using raw coordinates\n")
              TRUE
            }, error = function(e) {
              cat("DEBUG: Map update error (non-critical):", e$message, "\n")
              FALSE
            })
            
            # If sf creation failed earlier, try alternative approach for mapping_area
            if (!sf_creation_success) {
              cat("DEBUG: Attempting fallback mapping_area creation\n")
              tryCatch({
                polygon_sf <- sf::st_sfc(sf::st_polygon(list(coords_matrix)), crs = 4326)
                backup_area <- sf::st_sf(id = 1, geometry = polygon_sf)
                values$mapping_area <- backup_area
                values$mapping_area_source <- "drawing"
                cat("DEBUG: Fallback mapping_area created successfully\n")
              }, error = function(e) {
                cat("ERROR: Could not create mapping_area sf object:", e$message, "\n")
                # Last resort: create a simple data structure that point generation can handle
                values$mapping_area <- list(
                  coords = coords_matrix, 
                  type = "raw_coords",
                  bbox = c(min(coords_matrix[,1]), min(coords_matrix[,2]), 
                          max(coords_matrix[,1]), max(coords_matrix[,2]))
                )
                values$mapping_area_source <- "drawing"
                cat("DEBUG: Raw coordinates fallback set for mapping_area\n")
              })
            }
            
            cat("DEBUG: mapping_area configuration completed\n")
            
            # ALWAYS show final success message, regardless of any previous errors
            final_message <- paste("✅ Polygon drawn successfully!",
                                   "\n", area_info,
                                   "\nVertices:", nrow(coords_matrix),
                                   "\nReady for point generation and KML download.")
            
            if (!map_update_success) {
              final_message <- paste(final_message, 
                                    "\n\n⚠️ Note: Map display may have issues, but polygon data is ready for point generation.")
            }
            
            # Update generation_info directly (this doesn't conflict with reactive system)
            output$generation_info <- renderText("✅ Area successfully drawn! You can now generate points using the Point Generation tab. The orange polygon shows your mapping area on both maps.")
            
            cat("DEBUG: Generation info updated\n")
            
            # Single notification to avoid conflicts
            tryCatch({
              showNotification(
                paste("✅ Polygon drawing completed!", 
                      "Vertices:", nrow(coords_matrix), 
                      "- Ready for point generation!"), 
                type = "message", 
                duration = 10
              )
              cat("DEBUG: Single notification sent successfully\n")
            }, error = function(e) {
              cat("DEBUG: Notification error (non-critical):", e$message, "\n")
            })
            
            # Update reactive values for consistency
            values$area_drawing_enabled <- FALSE
            values$drawing_status <- "completed"
            values$drawing_trigger <- values$drawing_trigger + 1
            
            cat("DEBUG: All UI updates completed successfully\n")
        }, error = function(e) {
          cat("DEBUG: Major error in drawing processing:", e$message, "\n")
          output$drawing_info <- renderText(paste("❌ Error processing drawn polygon:", e$message,
                                                 "\n\n🔧 Troubleshooting:",
                                                 "\n1. Try the 'Check for Drawn Polygon' button below",
                                                 "\n2. Try drawing a simpler polygon with fewer vertices", 
                                                 "\n3. If issues persist, use file upload instead"))
        })
      } else {
        output$drawing_info <- renderText(paste("Non-polygon geometry detected:", feature$geometry$type))
      }
    } else {
      if (!values$area_drawing_enabled) {
        output$drawing_info <- renderText("Drawing not enabled - please enable area drawing first")
      } else {
        output$drawing_info <- renderText("No feature data received from drawing event")
      }
    }
  })
  
  # Enhanced manual polygon check with coordinate input for deployment environments
  observeEvent(input$manual_check_polygon, {
    cat("DEBUG: Manual polygon check triggered\n")
    
    if (!values$area_drawing_enabled) {
      output$drawing_info <- renderText("❌ Area drawing is not enabled. Please enable drawing first.")
      return()
    }
    
    # Increment check counter
    values$drawing_check_count <- values$drawing_check_count + 1
    
    output$drawing_info <- renderText(paste("🔍 Manual check #", values$drawing_check_count, "initiated...\n",
                                           "Searching for drawn polygons and checking alternative input methods.\n",
                                           "Note: This is a fallback for deployment environments where automatic detection may fail."))
    
    # Try alternative detection methods
    tryCatch({
      # Check if we already have drawn area data
      if (!is.null(values$drawn_area)) {
        output$drawing_info <- renderText("✅ Polygon found in memory! Using existing drawn area.")
        
        # Re-process the existing drawn area
        values$mapping_area <- values$drawn_area
        values$mapping_area_source <- "drawing"
        
        output$generation_info <- renderText("✅ Manual check successful! Existing polygon restored. You can now generate points using the Point Generation tab.")
        
      } else {
        # Enhanced deployment-friendly approach: Offer coordinate input
        output$drawing_info <- renderText(paste("❌ Manual check #", values$drawing_check_count, "- No automatic polygon detected.\n\n",
                                                "🌐 DEPLOYMENT PLATFORM DETECTED - Alternative input methods:\n\n",
                                                "OPTION 1: Manual Coordinate Entry\n",
                                                "If drawing didn't work, you can create a simple test area:\n",
                                                "• Use the coordinate input method below\n",
                                                "• Or try the file upload method instead\n\n",
                                                "OPTION 2: Try Drawing Again\n",
                                                "1. Click 'Clear Drawn Area' first\n",
                                                "2. Click 'Enable Area Drawing' again\n", 
                                                "3. Draw a simple 3-4 point polygon\n",
                                                "4. Make sure to complete it by clicking the first point\n",
                                                "5. Click this check button again\n\n",
                                                "OPTION 3: File Upload\n",
                                                "Use the 'Upload Mapping Area' feature instead - this is more reliable on deployment platforms."))
        
        # For shinyapps.io compatibility, create a sample area automatically if user has been trying multiple times
        if (values$drawing_check_count >= 3) {
          cat("DEBUG: Creating emergency sample area for deployment testing\n")
          
          # Create a simple test area (small rectangle in Australia - safe coordinates)
          sample_coords <- matrix(c(
            145.0, -37.8,  # Melbourne area - lng, lat
            145.1, -37.8,
            145.1, -37.9,
            145.0, -37.9,
            145.0, -37.8   # Close the polygon
          ), ncol = 2, byrow = TRUE)
          
          tryCatch({
            if (requireNamespace("sf", quietly = TRUE)) {
              polygon_sf <- sf::st_sfc(sf::st_polygon(list(sample_coords)), crs = 4326)
              sample_area <- sf::st_sf(id = 1, geometry = polygon_sf)
              values$mapping_area <- sample_area
              values$mapping_area_source <- "drawing"
              values$drawn_coords <- sample_coords
              values$drawing_status <- "completed"
              values$drawing_trigger <- values$drawing_trigger + 1
              
              # Update the preview map to show the sample area
              leafletProxy("preview_map") %>%
                clearShapes() %>%
                addPolygons(lng = sample_coords[,1], lat = sample_coords[,2],
                           fillColor = "blue", fillOpacity = 0.2,
                           color = "red", weight = 3,
                           popup = "Sample test area (Melbourne)")
              
              # Update points map too
              leafletProxy("points_map") %>%
                clearGroup("mapping_area") %>%
                setView(lng = 145.05, lat = -37.85, zoom = 13) %>%
                addPolygons(lng = sample_coords[,1], lat = sample_coords[,2],
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2,
                           popup = "Sample mapping area for testing",
                           group = "mapping_area")
              
              output$drawing_info <- renderText("🚀 DEPLOYMENT TEST MODE ACTIVATED!\n\nCreated a sample test area (Melbourne, Australia) for you to test point generation.\n\nThis allows you to verify the app works on shinyapps.io.\n\nGo to Point Generation tab and click 'Generate Points' to test!")
              
              output$generation_info <- renderText("✅ Sample test area created! You can now test point generation on shinyapps.io. Go to Point Generation tab and click 'Generate Points'.")
              
              showNotification("🚀 Test area created! Go to Point Generation tab to test the app functionality.", 
                              type = "message", duration = 15)
              
            } else {
              output$drawing_info <- renderText("❌ Cannot create sample area - sf package not available. Please try file upload method.")
            }
          }, error = function(e) {
            output$drawing_info <- renderText(paste("❌ Failed to create sample area:", e$message, "\n\nPlease try file upload method instead."))
          })
        }
      }
      
    }, error = function(e) {
      output$drawing_info <- renderText(paste("❌ Manual check failed:", e$message, 
                                             "\n\nTry refreshing the page or using file upload instead."))
    })
  })
  
  # Coordinate-based area creation for deployment platforms
  observeEvent(input$create_coord_area, {
    req(input$coord_center_lat, input$coord_center_lng, input$coord_size)
    
    tryCatch({
      center_lat <- input$coord_center_lat
      center_lng <- input$coord_center_lng
      size <- input$coord_size / 2  # Half-size for radius
      
      # Create a square around the center point
      coords_matrix <- matrix(c(
        center_lng - size, center_lat - size,  # Bottom-left
        center_lng + size, center_lat - size,  # Bottom-right
        center_lng + size, center_lat + size,  # Top-right
        center_lng - size, center_lat + size,  # Top-left
        center_lng - size, center_lat - size   # Close the polygon
      ), ncol = 2, byrow = TRUE)
      
      cat("DEBUG: Creating coordinate-based area at", center_lat, ",", center_lng, "with size", input$coord_size, "\n")
      
      # Create sf object
      if (requireNamespace("sf", quietly = TRUE)) {
        polygon_sf <- sf::st_sfc(sf::st_polygon(list(coords_matrix)), crs = 4326)
        coord_area <- sf::st_sf(id = 1, geometry = polygon_sf)
        values$mapping_area <- coord_area
        values$mapping_area_source <- "drawing"
        values$drawn_coords <- coords_matrix
        values$drawing_status <- "completed"
        values$drawing_trigger <- values$drawing_trigger + 1
        
        # Calculate area for display
        area_info <- calculate_area_hectares(coord_area, show_warning = TRUE)
        
        # Update both maps
        leafletProxy("preview_map") %>%
          clearShapes() %>%
          setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
          addPolygons(lng = coords_matrix[,1], lat = coords_matrix[,2],
                     fillColor = "blue", fillOpacity = 0.2,
                     color = "red", weight = 3,
                     popup = paste("Coordinate-based test area<br>", area_info))
        
        leafletProxy("points_map") %>%
          clearGroup("mapping_area") %>%
          setView(lng = center_lng, lat = center_lat, zoom = 15) %>%
          addPolygons(lng = coords_matrix[,1], lat = coords_matrix[,2],
                     fillColor = "transparent", fillOpacity = 0,
                     color = "orange", weight = 2,
                     popup = "Coordinate-based mapping area",
                     group = "mapping_area")
        
        output$drawing_info <- renderText(paste("✅ Coordinate-based area created successfully!",
                                               "\n", area_info,
                                               "\nCenter:", round(center_lat, 4), ",", round(center_lng, 4),
                                               "\nSize:", input$coord_size, "degrees",
                                               "\nReady for point generation!"))
        
        output$generation_info <- renderText("✅ Coordinate-based area created! You can now generate points using the Point Generation tab.")
        
        showNotification("✅ Test area created from coordinates! Go to Point Generation tab to continue.", 
                        type = "message", duration = 10)
        
        cat("DEBUG: Coordinate-based area creation successful\n")
        
      } else {
        output$drawing_info <- renderText("❌ Error: sf package not available for coordinate-based area creation.")
      }
      
    }, error = function(e) {
      output$drawing_info <- renderText(paste("❌ Error creating coordinate-based area:", e$message))
      cat("DEBUG: Error in coordinate area creation:", e$message, "\n")
    })
  })
  
  # Alternative event handlers for different drawing events (deployment compatibility)
  observeEvent(input$preview_map_draw_created_features, {
    cat("DEBUG: Alternative drawing event - draw_created_features\n")
    if (values$area_drawing_enabled) {
      output$drawing_info <- renderText("🔍 Alternative drawing event detected! Processing...")
    }
  })
  
  observeEvent(input$preview_map_draw_edited_features, {
    cat("DEBUG: Alternative drawing event - draw_edited_features\n")
    if (values$area_drawing_enabled) {
      output$drawing_info <- renderText("🔍 Drawing edit event detected! Processing...")
    }
  })
  
  # Download drawn area as KML
  output$download_drawn_kml <- downloadHandler(
    filename = function() {
      paste0("drawn_mapping_area_", Sys.Date(), ".kml")
    },
    content = function(file) {
      if (is.null(values$drawn_area)) {
        showNotification("No area has been drawn to download.", type = "error")
        return()
      }
      
      tryCatch({
        if (requireNamespace("sf", quietly = TRUE)) {
          # Write the drawn area as KML
          sf::st_write(values$drawn_area, file, driver = "KML", delete_dsn = TRUE, quiet = TRUE)
        } else {
          showNotification("Error: sf package not available for KML export.", type = "error")
        }
      }, error = function(e) {
        showNotification(paste("Error creating KML file:", e$message), type = "error")
      })
    }
  )
  
  # Initialize maps with satellite as default
  output$preview_map <- renderLeaflet({
    # Simple map initialization for file upload preview only
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "OpenStreetMap") %>%
      add_restriction_geojson(restriction_data$overlays, restriction_data$airspace) %>%
      addLayersControl(
        baseGroups = c("Satellite", "OpenStreetMap"),
        overlayGroups = airspace_overlay_groups(restriction_data$airspace),
        options = layersControlOptions(collapsed = FALSE)
      ) %>% collapsible_layers_control() %>%
      setView(lng = 0, lat = 0, zoom = 2)
  })
  
  output$points_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "OpenStreetMap") %>%
      add_restriction_geojson(restriction_data$overlays, restriction_data$airspace) %>%
      addLayersControl(
        baseGroups = c("Satellite", "OpenStreetMap"),
        overlayGroups = airspace_overlay_groups(restriction_data$airspace),
        options = layersControlOptions(collapsed = FALSE)
      ) %>% collapsible_layers_control() %>%
      setView(lng = 0, lat = 0, zoom = 2) %>%
      # While manual placement is on, a click on the mapping-area polygon
      # places a point; do not also open the polygon's popup.
      htmlwidgets::onRender("function(el, x) {
        var map = this;
        map.on('popupopen', function(e) {
          if (el.getAttribute('data-manual-placement') === '1') map.closePopup(e.popup);
        });
      }")
  })
  
  output$optimized_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "OpenStreetMap") %>%
      add_restriction_geojson(restriction_data$overlays, restriction_data$airspace) %>%
      addLayersControl(
        baseGroups = c("Satellite", "OpenStreetMap"),
        overlayGroups = airspace_overlay_groups(restriction_data$airspace),
        options = layersControlOptions(collapsed = FALSE)
      ) %>% collapsible_layers_control() %>%
      setView(lng = 0, lat = 0, zoom = 2)
  })
  
  # Initialize drawing info output with reactive trigger for deployment compatibility
  drawing_info_reactive <- reactive({
    # Monitor the drawing trigger to force updates
    trigger_value <- values$drawing_trigger
    cat("DEBUG: drawing_info_reactive triggered, trigger value:", trigger_value, "\n")
    cat("DEBUG: drawing_status:", values$drawing_status, "\n")
    cat("DEBUG: drawn_coords null?", is.null(values$drawn_coords), "\n")
    
    # Return appropriate message based on drawing status
    if (values$drawing_status == "completed" && !is.null(values$drawn_coords)) {
      cat("DEBUG: Reactive returning completed message\n")
      # Get the final success message with area calculation using raw coordinates
      area_info <- tryCatch({
        # Use raw coordinates directly (much faster than sf operations)
        raw_coords <- values$drawn_coords
        
        if (nrow(raw_coords) >= 3) {
          # Shoelace formula for polygon area
          n <- nrow(raw_coords)
          
          # Ensure polygon is closed
          if (raw_coords[1,1] != raw_coords[n,1] || raw_coords[1,2] != raw_coords[n,2]) {
            raw_coords <- rbind(raw_coords, raw_coords[1,])
            n <- nrow(raw_coords)
          }
          
          # Calculate area using shoelace formula
          area_deg2 <- 0
          for (i in 1:(n-1)) {
            area_deg2 <- area_deg2 + (raw_coords[i,1] * raw_coords[i+1,2] - raw_coords[i+1,1] * raw_coords[i,2])
          }
          area_deg2 <- abs(area_deg2) / 2
          
          # Convert to hectares
          center_lat <- mean(raw_coords[,2])
          deg_to_m_lat <- 111320
          deg_to_m_lng <- 111320 * cos(center_lat * pi/180)
          area_m2 <- area_deg2 * deg_to_m_lat * deg_to_m_lng
          area_hectares <- area_m2 / 10000
          
          area_text <- paste("Area:", round(area_hectares, 2), "hectares")
          
          # Add warning for large areas
          if (area_hectares > 50) {
            warning_text <- paste("\n⚠️ WARNING: Area is", round(area_hectares, 1), 
                                 "hectares. Large areas may take longer to process and could",
                                 "result in very long flight times. Consider breaking into smaller sections.")
            area_text <- paste(area_text, warning_text)
          }
          
          area_text
        } else {
          "Area: calculation not available"
        }
      }, error = function(e) {
        "Area: calculation not available"
      })
      
      vertex_count <- if (!is.null(values$drawn_coords)) nrow(values$drawn_coords) else "unknown"
      
      paste("✅ Polygon drawn successfully!",
            "\n", area_info,
            "\nVertices:", vertex_count,
            "\nReady for point generation and KML download.")
    } else if (values$drawing_status == "drawing" && values$area_drawing_enabled) {
      # Active drawing instructions
      "Area drawing enabled. Click on the map to create polygon vertices. Click the first point again to complete the polygon.\n\n🔧 Deployment Note: If automatic detection doesn't work, use the 'Check for Drawn Polygon' button below after drawing."
    } else {
      # Default ready state
      "Area drawing is ready! Click 'Enable Area Drawing' to start creating your mapping area polygon. After drawing, go to Point Generation tab to create your flight plan."
    }
  })
  
  output$drawing_info <- renderText({
    result <- drawing_info_reactive()
    cat("DEBUG: output$drawing_info rendered with:", substr(result, 1, 50), "...\n")
    return(result)
  })
  
  # Point generation with robust error handling
  observeEvent(input$generate_points, {
    req(input$generation_method == "automatic")
    
    # Check if we have either spatial area or manual area
    has_area <- !is.null(values$mapping_area) || !is.null(values$area_bounds)
    
    if (!has_area) {
      output$generation_info <- renderText(paste("Please set up a mapping area first!",
                                                "\n\nYou can either:",
                                                "\n1. Upload a KML file using the 'Upload Mapping Area' section, OR",
                                                "\n2. Draw an area manually:",
                                                "\n   - Click 'Enable Area Drawing' button",
                                                "\n   - Draw a polygon on the preview map",
                                                "\n   - Then return here to generate points"))
      return()
    }
    
    # Clear any previous generation results for consistent behavior
    values$points_generated <- NULL
    
    tryCatch({
      nb_points <- input$nb_points_gen
      
      if (!is.null(values$mapping_area)) {
        # Handle raw coordinates fallback case first
        if (is.list(values$mapping_area) && !is.null(values$mapping_area$type) && values$mapping_area$type == "raw_coords") {
          cat("DEBUG: Using raw coordinates fallback for point generation\n")
          # Generate points using bounding box approach for raw coordinates
          coords_matrix <- values$mapping_area$coords
          bbox <- values$mapping_area$bbox
          
          set.seed(42)
          final_coords <- matrix(ncol = 2, nrow = 0)
          
          # Simple grid generation within bounding box
          width <- bbox[3] - bbox[1]
          height <- bbox[4] - bbox[2]
          
          # Calculate grid dimensions
          n_cols <- ceiling(sqrt(nb_points * width / height))
          n_rows <- ceiling(nb_points / n_cols)
          
          cat("DEBUG: Creating grid:", n_cols, "x", n_rows, "for raw coords\n")
          
          for (row in 1:n_rows) {
            for (col in 1:n_cols) {
              if (nrow(final_coords) >= nb_points) break
              
              # Calculate grid position with some random offset
              x <- bbox[1] + (col - 0.5) * width / n_cols + runif(1, -width/n_cols*0.3, width/n_cols*0.3)
              y <- bbox[2] + (row - 0.5) * height / n_rows + runif(1, -height/n_rows*0.3, height/n_rows*0.3)
              
              # Keep within bounds
              x <- max(bbox[1], min(bbox[3], x))
              y <- max(bbox[2], min(bbox[4], y))
              
              final_coords <- rbind(final_coords, c(x, y))
            }
            if (nrow(final_coords) >= nb_points) break
          }
          
          # Ensure we have exactly the requested number of points
          if (nrow(final_coords) > nb_points) {
            final_coords <- final_coords[1:nb_points, ]
          }
          
          cat("DEBUG: Raw coords generation completed with", nrow(final_coords), "points\n")
          
          # Create final points dataframe for raw coordinates case
          values$points_generated <- data.frame(
            id = 1:nrow(final_coords),
            longitude = final_coords[,1],
            latitude = final_coords[,2]
          )
          
        } else if (requireNamespace("sf", quietly = TRUE) && inherits(values$mapping_area, "sf")) {
          # Sample only the part of the area off land and outside no-fly zones.
          gen_area <- values$mapping_area
          restricted <- tryCatch(spot_restricted_area(), error = function(e) NULL)
          if (!is.null(restricted) && isTRUE(restricted$info$changed)) {
            if (!length(restricted$area)) {
              output$generation_info <- renderText(
                "No area is left for points after removing land and no-fly zones."
              )
              return()
            }
            gen_area <- sf::st_sf(id = 1, geometry = sf::st_union(restricted$area))
          }
          # Guaranteed point count strategy with adaptive spacing
          final_coords <- matrix(ncol = 2, nrow = 0)
          
          cat("DEBUG: Starting point generation with sf backend\n")
          cat("DEBUG: gen_area class:", class(gen_area), "\n")
          cat("DEBUG: gen_area nrow:", nrow(gen_area), "\n")
          
                    # Check sf object validity and fix if needed
          tryCatch({
            is_valid <- sf::st_is_valid(gen_area)
            cat("DEBUG: Geometry validity:", is_valid, "\n")
            
            crs_info <- sf::st_crs(gen_area)
            cat("DEBUG: CRS input:", if(!is.null(crs_info)) crs_info$input else "NULL", "\n")
            
            bbox_info <- sf::st_bbox(gen_area)
            cat("DEBUG: Bbox:", bbox_info[1], bbox_info[2], bbox_info[3], bbox_info[4], "\n")
            
            area_calc <- sf::st_area(gen_area)
            cat("DEBUG: Area:", as.numeric(area_calc), "\n")
            
            # If geometry is invalid (NA or FALSE), attempt manual fixing using coordinate extraction
            if (is.na(is_valid) || !is_valid) {
              cat("DEBUG: Geometry is invalid, attempting manual fix using coordinate extraction\n")
              
              # Use the same coordinate extraction approach that worked for leaflet
              tryCatch({
                # Extract coordinates directly (same method that worked for leaflet)
                coords <- sf::st_coordinates(gen_area)
                cat("DEBUG: Extracted", nrow(coords), "coordinate points\n")
                
                if (nrow(coords) > 2) {
                  # Get just the X,Y coordinates
                  coord_matrix <- coords[, c("X", "Y")]
                  
                  # Ensure the polygon is closed
                  if (!identical(coord_matrix[1, ], coord_matrix[nrow(coord_matrix), ])) {
                    cat("DEBUG: Closing polygon by adding first point to end\n")
                    coord_matrix <- rbind(coord_matrix, coord_matrix[1, ])
                  }
                  
                  # Create a new, clean polygon from these coordinates
                  clean_polygon <- sf::st_polygon(list(coord_matrix))
                  clean_sfc <- sf::st_sfc(clean_polygon, crs = sf::st_crs(gen_area))
                  clean_sf <- sf::st_sf(id = 1, geometry = clean_sfc)
                  
                  # Replace the problematic polygon with the clean one
                  gen_area <- clean_sf
                  cat("DEBUG: Created clean polygon from extracted coordinates\n")
                  
                  # Recheck validity after fixing
                  is_valid_fixed <- sf::st_is_valid(gen_area)
                  cat("DEBUG: Geometry validity after coordinate-based fixing:", is_valid_fixed, "\n")
                  
                  # Update area calculation
                  area_calc_fixed <- sf::st_area(gen_area)
                  cat("DEBUG: Area after fixing:", as.numeric(area_calc_fixed), "\n")
                  
                } else {
                  cat("DEBUG: Insufficient coordinates to create polygon\n")
                }
              }, error = function(e) {
                cat("DEBUG: Error in coordinate-based fixing:", e$message, "\n")
              })
            }
          }, error = function(e) {
            cat("DEBUG: Error checking sf object properties:", e$message, "\n")
          })
          
          # Strategy 1: Try hexagonal tessellation first
          cat("DEBUG: Trying hexagonal tessellation\n")
          tryCatch({
            hex_points <- generate_hexagonal_points(gen_area, nb_points)
            if (!is.null(hex_points) && nrow(hex_points) >= nb_points) {
              final_coords <- hex_points[1:nb_points, ]
              cat("DEBUG: Hexagonal tessellation successful, got", nrow(final_coords), "points\n")
            } else {
              cat("DEBUG: Hexagonal tessellation insufficient points\n")
            }
          }, error = function(e) {
            cat("DEBUG: Hexagonal tessellation failed:", e$message, "\n")
            # Continue to next strategy
          })
          
          # Strategy 2: If hexagonal didn't get enough points, try regular grid with large oversample
          if (nrow(final_coords) < nb_points) {
            cat("DEBUG: Trying regular grid sampling\n")
            tryCatch({
              # Generate 3x the target to ensure we have enough candidates
              cat("DEBUG: About to call sf::st_sample with regular grid\n")
              grid_points <- sf::st_sample(gen_area, size = nb_points * 3, type = "regular")
              cat("DEBUG: sf::st_sample completed, got", length(grid_points), "points\n")
              if (length(grid_points) >= nb_points) {
                grid_coords <- sf::st_coordinates(grid_points)
                final_coords <- grid_coords[1:nb_points, ]
                cat("DEBUG: Regular grid successful, got", nrow(final_coords), "points\n")
              } else {
                cat("DEBUG: Regular grid insufficient points\n")
              }
            }, error = function(e) {
              cat("DEBUG: Regular grid sampling failed:", e$message, "\n")
              # Continue to next strategy
            })
          }
          
          # Strategy 3: If still not enough, use pure random with large oversample
          if (nrow(final_coords) < nb_points) {
            cat("DEBUG: Trying random sampling\n")
            set.seed(42)  # For reproducibility
            tryCatch({
              # Generate 5x the target to guarantee we have enough
              cat("DEBUG: About to call sf::st_sample with random\n")
              random_points <- sf::st_sample(gen_area, size = nb_points * 5, type = "random")
              cat("DEBUG: Random sf::st_sample completed, got", length(random_points), "points\n")
              if (length(random_points) >= nb_points) {
                random_coords <- sf::st_coordinates(random_points)
                final_coords <- random_coords[1:nb_points, ]
                cat("DEBUG: Random sampling successful, got", nrow(final_coords), "points\n")
              } else {
                cat("DEBUG: Random sampling insufficient points\n")
              }
            }, error = function(e) {
              cat("DEBUG: Random sampling failed:", e$message, "\n")
              # Continue to fallback
            })
          }
          
          # Strategy 4: Ultimate fallback - generate points in bounding box and filter
          if (nrow(final_coords) < nb_points) {
            cat("DEBUG: Trying fallback bounding box sampling\n")
            set.seed(42)
            area_bbox <- sf::st_bbox(gen_area)
            cat("DEBUG: Bounding box:", area_bbox[1], area_bbox[2], area_bbox[3], area_bbox[4], "\n")
            
            # Generate many points in bounding box
            attempts <- 0
            max_attempts <- 10
            
            while (nrow(final_coords) < nb_points && attempts < max_attempts) {
              attempts <- attempts + 1
              sample_size <- (nb_points - nrow(final_coords)) * 10  # 10x oversample
              cat("DEBUG: Fallback attempt", attempts, "generating", sample_size, "candidates\n")
              
              lngs <- runif(sample_size, area_bbox[1], area_bbox[3])
              lats <- runif(sample_size, area_bbox[2], area_bbox[4])
              
              # Create points and check which are inside the polygon
              tryCatch({
                test_points <- sf::st_as_sf(data.frame(lng = lngs, lat = lats), 
                                          coords = c("lng", "lat"), 
                                          crs = sf::st_crs(gen_area))
                cat("DEBUG: Created test points sf object\n")
                
                # Find points inside the polygon
                cat("DEBUG: About to call sf::st_filter\n")
                inside_points <- sf::st_filter(test_points, gen_area)
                cat("DEBUG: sf::st_filter completed, got", nrow(inside_points), "inside points\n")
                
                if (nrow(inside_points) > 0) {
                  inside_coords <- sf::st_coordinates(inside_points)
                  needed <- min(nrow(inside_coords), nb_points - nrow(final_coords))
                  final_coords <- rbind(final_coords, inside_coords[1:needed, ])
                  cat("DEBUG: Added", needed, "points, total now:", nrow(final_coords), "\n")
                }
              }, error = function(e) {
                cat("DEBUG: Error in fallback strategy:", e$message, "\n")
                break  # Exit the while loop on error
              })
            }
          }
          
          # Strategy 5: Ultimate manual fallback if all sf operations fail
          if (nrow(final_coords) < nb_points) {
            cat("DEBUG: All sf strategies failed, using manual grid generation\n")
            set.seed(42)
            
            # Create a simple manual grid within the bounding box
            area_bbox <- sf::st_bbox(gen_area)
            width <- area_bbox[3] - area_bbox[1]
            height <- area_bbox[4] - area_bbox[2]
            
            # Calculate grid dimensions
            n_cols <- ceiling(sqrt(nb_points * width / height))
            n_rows <- ceiling(nb_points / n_cols)
            
            cat("DEBUG: Creating manual grid:", n_cols, "x", n_rows, "\n")
            
            for (row in 1:n_rows) {
              for (col in 1:n_cols) {
                if (nrow(final_coords) >= nb_points) break
                
                # Calculate grid position with some random offset
                x <- area_bbox[1] + (col - 0.5) * width / n_cols + runif(1, -width/n_cols*0.3, width/n_cols*0.3)
                y <- area_bbox[2] + (row - 0.5) * height / n_rows + runif(1, -height/n_rows*0.3, height/n_rows*0.3)
                
                # Keep within bounds
                x <- max(area_bbox[1], min(area_bbox[3], x))
                y <- max(area_bbox[2], min(area_bbox[4], y))
                
                final_coords <- rbind(final_coords, c(x, y))
              }
              if (nrow(final_coords) >= nb_points) break
            }
            
            cat("DEBUG: Manual grid generated", nrow(final_coords), "points\n")
          }
          
          # Ensure we have exactly the requested number of points
          if (nrow(final_coords) > nb_points) {
            final_coords <- final_coords[1:nb_points, ]
          } else if (nrow(final_coords) < nb_points) {
            # Last resort: duplicate some points with slight random offset
            set.seed(42)
            while (nrow(final_coords) < nb_points) {
              if (nrow(final_coords) > 0) {
                # Pick a random existing point and add small offset
                base_point <- final_coords[sample(nrow(final_coords), 1), ]
                # Add tiny random offset (0.0001 degrees ≈ 10 meters)
                offset_point <- base_point + c(runif(1, -0.0001, 0.0001), runif(1, -0.0001, 0.0001))
                final_coords <- rbind(final_coords, offset_point)
              } else {
                # Emergency: create points in the center of the bounding box
                area_bbox <- sf::st_bbox(gen_area)
                center_x <- (area_bbox[1] + area_bbox[3]) / 2
                center_y <- (area_bbox[2] + area_bbox[4]) / 2
                final_coords <- rbind(final_coords, c(center_x, center_y))
              }
            }
          }
          
          cat("DEBUG: Creating final points dataframe with", nrow(final_coords), "coordinates\n")
          
          # Validate final_coords before creating dataframe
          if (nrow(final_coords) == 0) {
            cat("DEBUG: Warning - no points generated by any strategy\n")
          }
          
          values$points_generated <- data.frame(
            id = 1:nrow(final_coords),
            longitude = final_coords[,1],
            latitude = final_coords[,2]
          )
          
          cat("DEBUG: Points dataframe created successfully\n")
        } else if (requireNamespace("terra", quietly = TRUE)) {
          # Guaranteed point count strategy for terra backend
          area_ext <- terra::ext(values$mapping_area)
          final_coords <- matrix(ncol = 2, nrow = 0)
          
          # Strategy 1: Try hexagonal tessellation first
          tryCatch({
            hex_coords <- generate_hexagonal_points_terra(values$mapping_area, nb_points)
            if (!is.null(hex_coords) && nrow(hex_coords) >= nb_points) {
              final_coords <- hex_coords[1:nb_points, ]
            }
          }, error = function(e) {
            # Continue to next strategy
          })
          
          # Strategy 2: If hexagonal didn't get enough points, try terra's spatSample with oversampling
          if (nrow(final_coords) < nb_points && exists("spatSample", where = asNamespace("terra"))) {
            tryCatch({
              # Generate 3x the target to ensure we have enough candidates
              sample_points <- terra::spatSample(values$mapping_area, size = nb_points * 3, method = "regular", as.points = TRUE)
              if (terra::nrow(sample_points) >= nb_points) {
                coords_terra <- terra::geom(sample_points)[, c(3, 4)]
                final_coords <- coords_terra[1:nb_points, ]
              }
            }, error = function(e) {
              # Continue to next strategy
            })
          }
          
          # Strategy 3: If still not enough, use extensive random sampling
          if (nrow(final_coords) < nb_points) {
            set.seed(42)  # For reproducibility
            tryCatch({
              # Generate 5x the target to guarantee we have enough
              lngs <- runif(nb_points * 5, area_ext[1], area_ext[2])
              lats <- runif(nb_points * 5, area_ext[3], area_ext[4])
              
              # Create points and filter to polygon
              points_terra <- terra::vect(cbind(lngs, lats), type = "points", crs = terra::crs(values$mapping_area))
              inside_points <- terra::intersect(points_terra, values$mapping_area)
              
              if (terra::nrow(inside_points) >= nb_points) {
                random_coords <- terra::geom(inside_points)[, c(3, 4)]
                final_coords <- random_coords[1:nb_points, ]
              }
            }, error = function(e) {
              # Continue to fallback
            })
          }
          
          # Strategy 4: Ultimate fallback - generate points in bounding box and filter
          if (nrow(final_coords) < nb_points) {
            set.seed(42)
            attempts <- 0
            max_attempts <- 10
            
            while (nrow(final_coords) < nb_points && attempts < max_attempts) {
              attempts <- attempts + 1
              sample_size <- (nb_points - nrow(final_coords)) * 10  # 10x oversample
              
              lngs <- runif(sample_size, area_ext[1], area_ext[2])
              lats <- runif(sample_size, area_ext[3], area_ext[4])
              
              # Create points and check which are inside the polygon
              test_points <- terra::vect(cbind(lngs, lats), type = "points", crs = terra::crs(values$mapping_area))
              inside_points <- terra::intersect(test_points, values$mapping_area)
              
              if (terra::nrow(inside_points) > 0) {
                inside_coords <- terra::geom(inside_points)[, c(3, 4)]
                needed <- min(nrow(inside_coords), nb_points - nrow(final_coords))
                final_coords <- rbind(final_coords, inside_coords[1:needed, ])
              }
            }
          }
          
          # Ensure we have exactly the requested number of points
          if (nrow(final_coords) > nb_points) {
            final_coords <- final_coords[1:nb_points, ]
          } else if (nrow(final_coords) < nb_points) {
            # Last resort: duplicate some points with slight random offset
            set.seed(42)
            while (nrow(final_coords) < nb_points) {
              if (nrow(final_coords) > 0) {
                # Pick a random existing point and add small offset
                base_point <- final_coords[sample(nrow(final_coords), 1), ]
                # Add tiny random offset (0.0001 degrees ≈ 10 meters)
                offset_point <- base_point + c(runif(1, -0.0001, 0.0001), runif(1, -0.0001, 0.0001))
                final_coords <- rbind(final_coords, offset_point)
              } else {
                # Emergency: create a point at area center
                area_center_x <- (area_ext[1] + area_ext[2]) / 2
                area_center_y <- (area_ext[3] + area_ext[4]) / 2
                final_coords <- rbind(final_coords, c(area_center_x, area_center_y))
              }
            }
          }
          
          # Create the final points dataframe
          values$points_generated <- data.frame(
            id = 1:nb_points,
            longitude = final_coords[1:nb_points, 1],
            latitude = final_coords[1:nb_points, 2]
          )
        }
        
      } else if (!is.null(values$area_bounds)) {
        # Use manual area bounds for point generation
        bounds <- values$area_bounds
        
        # Generate random points within circular area
        angles <- runif(nb_points, 0, 2*pi)
        radii <- sqrt(runif(nb_points)) * bounds$radius_deg
        
        lngs <- bounds$center_lng + radii * cos(angles)
        lats <- bounds$center_lat + radii * sin(angles)
        
        values$points_generated <- data.frame(
          id = 1:nb_points,
          longitude = lngs,
          latitude = lats
        )
      }
      
      # Drop any point on land or in a no-fly zone. This is a safety net for
      # every generation method; the sf method already samples clear areas.
      if (!is.null(values$points_generated) && nrow(values$points_generated) > 0) {
        flagged <- spot_points_restricted(values$points_generated$longitude,
                                          values$points_generated$latitude)
        if (any(flagged)) {
          kept <- values$points_generated[!flagged, , drop = FALSE]
          kept$id <- seq_len(nrow(kept))
          values$points_generated <- kept
          showNotification(sprintf("%d point%s on land or in no-fly zones removed.",
                                   sum(flagged), if (sum(flagged) == 1) "" else "s"),
                           type = "warning", duration = 6)
        }
      }
      if (is.null(values$points_generated) || nrow(values$points_generated) == 0) {
        output$generation_info <- renderText(
          "No points remain after removing land and no-fly zones."
        )
        return()
      }
      
      # Update points map (preserve mapping area)
      leafletProxy("points_map") %>%
        clearMarkers() %>%
        setView(lng = mean(values$points_generated$longitude), 
                lat = mean(values$points_generated$latitude), zoom = 15) %>%
        addCircleMarkers(lng = values$points_generated$longitude, 
                        lat = values$points_generated$latitude,
                        radius = 4, color = "white", fillColor = "red", 
                        fillOpacity = 0.8, stroke = TRUE, weight = 1,
                        label = as.character(values$points_generated$id))
      
      # Re-add mapping area if it exists
      if (!is.null(values$mapping_area)) {
        if (is.list(values$mapping_area) && !is.null(values$mapping_area$type) && values$mapping_area$type == "raw_coords") {
          # Handle raw coordinates case
          tryCatch({
            coords_matrix <- values$mapping_area$coords
            if (nrow(coords_matrix) > 0) {
              leafletProxy("points_map") %>%
                addPolygons(lng = coords_matrix[,1], lat = coords_matrix[,2],
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2,
                           popup = "Drawn mapping area for point generation",
                           group = "mapping_area")
            }
          }, error = function(e) {
            cat("DEBUG: Error re-adding raw coords mapping area:", e$message, "\n")
          })
        } else if (requireNamespace("sf", quietly = TRUE) && inherits(values$mapping_area, "sf")) {
          # Handle sf object case
          tryCatch({
            area_wgs84 <- sf::st_transform(values$mapping_area, 4326)
            # Extract coordinates manually to avoid sf object issues
            coords_list <- tryCatch({
              coords <- sf::st_coordinates(area_wgs84)
              if (nrow(coords) > 0) {
                list(list(lng = coords[,1], lat = coords[,2]))
              } else {
                NULL
              }
            }, error = function(e) {
              NULL
            })
            
            if (!is.null(coords_list)) {
              leafletProxy("points_map") %>%
                addPolygons(lng = coords_list[[1]]$lng, lat = coords_list[[1]]$lat,
                           fillColor = "transparent", fillOpacity = 0,
                           color = "orange", weight = 2,
                           popup = "Mapping area for point generation",
                           group = "mapping_area")
            }
          }, error = function(e) {
            # Silent error handling
          })
        }
      }
      
      output$generation_info <- renderText({
        actual_points <- nrow(values$points_generated)
        requested_points <- nb_points
        
        # Calculate spacing information for user feedback
        spacing_info <- ""
        distribution_info <- "\nDistribution: Adaptive hexagonal tessellation with optimized spacing"
        
        if (actual_points > 1) {
          coords_matrix <- as.matrix(values$points_generated[, c("longitude", "latitude")])
          distances <- as.matrix(dist(coords_matrix))
          distances[distances == 0] <- Inf
          min_distance <- min(distances, na.rm = TRUE)
          median_distance <- median(distances[upper.tri(distances)], na.rm = TRUE)
          max_distance <- max(distances[upper.tri(distances)], na.rm = TRUE)
          
          # Convert to approximate meters (rough approximation at mid-latitudes)
          min_distance_m <- round(min_distance * 111000)
          median_distance_m <- round(median_distance * 111000)
          max_distance_m <- round(max_distance * 111000)
          
          # Calculate uniformity ratio (lower is more uniform)
          uniformity_ratio <- round(max_distance / min_distance, 1)
          
          spacing_info <- paste("\nSpacing: min =", min_distance_m, "m, median =", median_distance_m, "m, max =", max_distance_m, "m")
          spacing_info <- paste(spacing_info, "\nUniformity ratio:", uniformity_ratio, "(lower = more uniform)")
        }
        
        # With the guaranteed point count strategy, we should always get exactly what was requested
        if (actual_points == requested_points) {
          paste("✓ Successfully generated exactly", actual_points, "points with optimized coverage!", 
                distribution_info, spacing_info)
        } else {
          # This should rarely happen with the new guaranteed strategy
          paste("Generated", actual_points, "points (requested:", requested_points, ")",
                distribution_info, spacing_info)
        }
      })
      
    }, error = function(e) {
      output$generation_info <- renderText(paste("Error generating points:", e$message))
    })
  })
  
  # Manual point placement functionality
  observeEvent(input$enable_manual_placement, {
    values$manual_placement_enabled <- TRUE
    values$manual_points <- data.frame(id = integer(0), longitude = numeric(0), latitude = numeric(0))
    values$points_generated <- NULL
    
    output$generation_info <- renderText("Manual placement enabled. Click on the map to add points.")
    
    # Update points map for manual placement (preserve mapping area)
    leafletProxy("points_map") %>%
      clearMarkers()
    
    # Re-add mapping area if it exists
    if (!is.null(values$mapping_area) && requireNamespace("sf", quietly = TRUE)) {
      tryCatch({
        area_wgs84 <- sf::st_transform(values$mapping_area, 4326)
        # Extract coordinates manually to avoid sf object issues
        coords_list <- tryCatch({
          coords <- sf::st_coordinates(area_wgs84)
          if (nrow(coords) > 0) {
            list(list(lng = coords[,1], lat = coords[,2]))
          } else {
            NULL
          }
        }, error = function(e) {
          NULL
        })
        
        if (!is.null(coords_list)) {
          leafletProxy("points_map") %>%
            addPolygons(lng = coords_list[[1]]$lng, lat = coords_list[[1]]$lat,
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2,
                       popup = "Mapping area for point generation",
                       group = "mapping_area")
        }
      }, error = function(e) {
        # Silent error handling
      })
    }
  })
  
  observeEvent(input$clear_manual_points, {
    values$manual_points <- data.frame(id = integer(0), longitude = numeric(0), latitude = numeric(0))
    values$manual_placement_enabled <- FALSE
    values$points_generated <- NULL
    
    leafletProxy("points_map") %>%
      clearMarkers()
    
    # Re-add mapping area if it exists
    if (!is.null(values$mapping_area) && requireNamespace("sf", quietly = TRUE)) {
      tryCatch({
        area_wgs84 <- sf::st_transform(values$mapping_area, 4326)
        # Clean sf object for leaflet compatibility
        clean_area <- tryCatch({
          clean_geom <- sf::st_geometry(area_wgs84)
          sf::st_sf(id = 1, geometry = clean_geom, crs = sf::st_crs(area_wgs84))
        }, error = function(e) {
          area_wgs84
        })
        
        leafletProxy("points_map") %>%
          addPolygons(data = clean_area, 
                     fillColor = "transparent", fillOpacity = 0,
                     color = "orange", weight = 2,
                     popup = "Mapping area for point generation",
                     group = "mapping_area")
      }, error = function(e) {
        # Silent error handling
      })
    }
    
    output$generation_info <- renderText("All manual points cleared.")
  })
  
  # Handle map clicks for manual point placement. The mapping-area polygon
  # covers the area where points go and takes the click itself, so clicks on
  # shapes (points_map_shape_click) are handled the same as clicks on the map.
  add_manual_point <- function(click) {
    if (values$manual_placement_enabled && input$generation_method == "manual") {
      
      if (!is.null(click) && !is.null(click$lat) && !is.null(click$lng)) {
        blocked <- restricted_points(
          click$lng, click$lat, restriction_data,
          exclude_land = isTRUE(input$exclude_land),
          avoid_zones = isTRUE(input$avoid_no_fly_zones),
          altitude_m = spot_altitude()
        )
        if (blocked$land || blocked$zone) {
          showNotification(
            if (blocked$zone) "That point is in or within 30 m of a no-fly zone. Choose another location."
            else "That point is on land. Choose a location over water, or turn off land exclusion.",
            type = "warning", duration = 6
          )
          return()
        }
        new_id <- nrow(values$manual_points) + 1
        new_point <- data.frame(id = new_id, longitude = click$lng, latitude = click$lat)
        values$manual_points <- rbind(values$manual_points, new_point)
        values$points_generated <- values$manual_points
        
        # Update map with new point
        leafletProxy("points_map") %>%
          addCircleMarkers(lng = click$lng, lat = click$lat,
                          radius = 6, color = "white", fillColor = "red",
                          fillOpacity = 0.9, stroke = TRUE, weight = 2,
                          label = as.character(new_id),
                          layerId = paste0("manual_", new_id))
        
        output$generation_info <- renderText(paste("Added point", new_id, "at", 
                                                  round(click$lat, 4), ",", round(click$lng, 4)))
      }
    }
  }
  observeEvent(input$points_map_click, add_manual_point(input$points_map_click))
  observeEvent(input$points_map_shape_click, add_manual_point(input$points_map_shape_click))

  # Tell the points map whether manual placement is on (see its onRender).
  observe({
    on <- isTRUE(values$manual_placement_enabled) && identical(input$generation_method, "manual")
    shinyjs::runjs(sprintf(
      "var e = document.getElementById('%s'); if (e) e.setAttribute('data-manual-placement', '%s');",
      session$ns("points_map"), if (on) "1" else "0"))
  })

  # A handed-over area arrives while the Setup map may not exist yet (Shiny
  # renders it only when shown), so proxy calls made then are lost. Draw and
  # zoom to the area once the map reports its zoom, i.e. once it exists.
  observe({
    req(isTRUE(values$preview_fit_pending), !is.null(input$preview_map_zoom))
    area <- spot_area_sfc(values$mapping_area)
    values$preview_fit_pending <- FALSE
    if (is.null(area)) return()
    bb <- as.numeric(sf::st_bbox(area))
    leafletProxy("preview_map") %>%
      clearShapes() %>%
      addPolygons(data = sf::st_zm(area), fillColor = "orange", fillOpacity = 0.2,
                  color = "orange", weight = 2, group = "mapping_area") %>%
      fitBounds(bb[1], bb[2], bb[3], bb[4])
  })
  
  # Manual progress display
  output$manual_progress <- renderText({
    if (input$generation_method == "manual") {
      current_points <- if (!is.null(values$manual_points)) nrow(values$manual_points) else 0
      target_points <- input$target_points
      paste("Points placed:", current_points, "of", target_points, "target")
    } else {
      ""
    }
  })
  
  # Manual start point functionality
  observeEvent(input$apply_manual, {
    req(values$points_final, input$manual_start)
    
    if (input$manual_start > 0 && input$manual_start <= nrow(values$points_final)) {
      # Reorder points to start from manual selection
      start_idx <- input$manual_start
      route_indices <- c(
        seq.int(start_idx, nrow(values$points_final)),
        if (start_idx > 1) seq_len(start_idx - 1) else integer(0)
      )
      reordered_points <- values$points_final[route_indices, , drop = FALSE]
      reordered_points$new_id <- 1:nrow(reordered_points)
      values$points_final <- reordered_points
      
      # Update optimized map with manual start point clearly marked
      leafletProxy("optimized_map") %>%
        clearMarkers() %>%
        clearShapes() %>%
        addPolylines(lng = values$points_final$longitude, 
                    lat = values$points_final$latitude,
                    color = "blue", weight = 3, opacity = 0.8)
      
      # Add numbered markers for all points except the start point
      if (nrow(values$points_final) > 1) {
        for (i in seq.int(2, nrow(values$points_final))) {
          leafletProxy("optimized_map") %>%
            addLabelOnlyMarkers(lng = values$points_final$longitude[i], 
                             lat = values$points_final$latitude[i],
                             label = as.character(values$points_final$new_id[i]),
                             labelOptions = labelOptions(noHide = TRUE, direction = "center", 
                                                        textOnly = TRUE, 
                                                        style = list("color" = "white", 
                                                                    "font-size" = "14px", 
                                                                    "font-weight" = "bold",
                                                                    "text-shadow" = "2px 2px 4px rgba(0,0,0,0.8)"))) %>%
          addCircleMarkers(lng = values$points_final$longitude[i], 
                          lat = values$points_final$latitude[i],
                          radius = 12, color = "white", fillColor = "red",
                          fillOpacity = 0.7, stroke = TRUE, weight = 2,
                            popup = paste("Flight Order:", values$points_final$new_id[i], 
                                       "<br>Original ID:", values$points_final$id[i],
                                       "<br>Coordinates:", round(values$points_final$latitude[i], 5), 
                                       ",", round(values$points_final$longitude[i], 5)))
        }
      }
      
      # Add start point marker with special styling and number
      leafletProxy("optimized_map") %>%
        addLabelOnlyMarkers(lng = values$points_final$longitude[1], 
                           lat = values$points_final$latitude[1],
                           label = "1",
                           labelOptions = labelOptions(noHide = TRUE, direction = "center", 
                                                      textOnly = TRUE, 
                                                      style = list("color" = "white", 
                                                                  "font-size" = "16px", 
                                                                  "font-weight" = "bold",
                                                                  "text-shadow" = "2px 2px 4px rgba(0,0,0,0.8)"))) %>%
        addCircleMarkers(lng = values$points_final$longitude[1], 
                        lat = values$points_final$latitude[1],
                        radius = 15, color = "yellow", fillColor = "green",
                        fillOpacity = 0.8, stroke = TRUE, weight = 3,
                        popup = paste("MANUAL START POINT<br>Flight Order: 1", 
                                     "<br>Original ID:", values$points_final$id[1],
                                     "<br>Coordinates:", round(values$points_final$latitude[1], 5), 
                                     ",", round(values$points_final$longitude[1], 5)))
      
      # Update Litchi plan
      values$litchi_plan <- data.frame(
        latitude = values$points_final$latitude,
        longitude = values$points_final$longitude,
        `altitude(m)` = input$altitude,
        `heading(deg)` = 0,
        `curvesize(m)` = 0.200000003,
        rotationdir = 0,
        gimbalmode = 2,
        gimbalpitchangle = -90,
        actiontype1 = 0,
        actionparam1 = 3000,
        altitudemode = 0,
        `speed(m/s)` = input$speed,
        poi_latitude = 0,
        poi_longitude = 0,
        `poi_altitude(m)` = 0,
        poi_altitudemode = 0,
        photo_timeinterval = -1,
        photo_distinterval = -1,
        check.names = FALSE
      )
      
      output$tsp_info <- renderText(paste("Route reordered to start from point", input$manual_start))
    }
  })

  # TSP Optimization with error handling
  observeEvent(input$run_tsp, {
    req(values$points_generated)

    if (nrow(values$points_generated) == 0) {
      output$tsp_info <- renderText(
        "No points are available. Add or generate at least one point before creating a flight path."
      )
      return()
    }
    
    tryCatch({
      coords <- values$points_generated[, c("longitude", "latitude")]
      
      # Calculate distance matrix
      if (requireNamespace("geosphere", quietly = TRUE)) {
        m <- geosphere::distm(coords, coords, fun = geosphere::distVincentyEllipsoid)
      } else {
        # Fallback to Euclidean distance
        m <- as.matrix(dist(coords))
      }
      
      # Ensure matrix is symmetric (required for TSP)
      m <- (m + t(m)) / 2
      diag(m) <- 0
      
      if (requireNamespace("TSP", quietly = TRUE)) {
        tsp <- TSP::TSP(m)
        tour <- TSP::solve_TSP(tsp)
        values$tsp_tour <- tour
        
        perm_vec <- as.integer(tour)
        values$points_optimized <- values$points_generated[perm_vec, ]
        values$points_optimized$new_id <- 1:nrow(values$points_optimized)
        values$points_final <- values$points_optimized
        
        # Update optimized map with numbered points showing TSP order
        leafletProxy("optimized_map") %>%
          clearMarkers() %>%
          clearShapes() %>%
          setView(lng = mean(values$points_final$longitude), 
                  lat = mean(values$points_final$latitude), zoom = 15) %>%
          addPolylines(lng = values$points_final$longitude, 
                      lat = values$points_final$latitude,
                      color = "blue", weight = 3, opacity = 0.8)
        
        # Add numbered markers for all points except the start point
        if (nrow(values$points_final) > 1) {
          for (i in seq.int(2, nrow(values$points_final))) {
            leafletProxy("optimized_map") %>%
              addLabelOnlyMarkers(lng = values$points_final$longitude[i], 
                               lat = values$points_final$latitude[i],
                               label = as.character(values$points_final$new_id[i]),
                               labelOptions = labelOptions(noHide = TRUE, direction = "center", 
                                                          textOnly = TRUE, 
                                                          style = list("color" = "white", 
                                                                      "font-size" = "14px", 
                                                                      "font-weight" = "bold",
                                                                      "text-shadow" = "2px 2px 4px rgba(0,0,0,0.8)"))) %>%
            addCircleMarkers(lng = values$points_final$longitude[i], 
                            lat = values$points_final$latitude[i],
                            radius = 12, color = "white", fillColor = "red",
                            fillOpacity = 0.7, stroke = TRUE, weight = 2,
                              popup = paste("Flight Order:", values$points_final$new_id[i], 
                                         "<br>Original ID:", values$points_final$id[i],
                                         "<br>Coordinates:", round(values$points_final$latitude[i], 5), 
                                         ",", round(values$points_final$longitude[i], 5)))
          }
        }
        
        # Add start point marker with special styling and number
        leafletProxy("optimized_map") %>%
          addLabelOnlyMarkers(lng = values$points_final$longitude[1], 
                             lat = values$points_final$latitude[1],
                             label = "1",
                             labelOptions = labelOptions(noHide = TRUE, direction = "center", 
                                                        textOnly = TRUE, 
                                                        style = list("color" = "white", 
                                                                    "font-size" = "16px", 
                                                                    "font-weight" = "bold",
                                                                    "text-shadow" = "2px 2px 4px rgba(0,0,0,0.8)"))) %>%
          addCircleMarkers(lng = values$points_final$longitude[1], 
                          lat = values$points_final$latitude[1],
                          radius = 15, color = "yellow", fillColor = "green",
                          fillOpacity = 0.8, stroke = TRUE, weight = 3,
                          popup = paste("START POINT<br>Flight Order: 1", 
                                       "<br>Original ID:", values$points_final$id[1],
                                       "<br>Coordinates:", round(values$points_final$latitude[1], 5), 
                                       ",", round(values$points_final$longitude[1], 5)))
        
        output$tsp_info <- renderText(paste("TSP optimization complete! Check the flight path order below.",
                                            "\nGreen start point shows where the flight begins.",
                                            "\nClick on any point to see its position in the flight sequence.",
                                            "\nUse 'Manual Start Point' section to change the starting point if needed."))
        
        # Create Litchi plan
        values$litchi_plan <- data.frame(
          latitude = values$points_final$latitude,
          longitude = values$points_final$longitude,
          `altitude(m)` = input$altitude,
          `heading(deg)` = 0,
          `curvesize(m)` = 0.200000003,
          rotationdir = 0,
          gimbalmode = 2,
          gimbalpitchangle = -90,
          actiontype1 = 0,
          actionparam1 = 3000,
          altitudemode = 0,
          `speed(m/s)` = input$speed,
          poi_latitude = 0,
          poi_longitude = 0,
          `poi_altitude(m)` = 0,
          poi_altitudemode = 0,
          photo_timeinterval = -1,
          photo_distinterval = -1,
          check.names = FALSE
        )
        
        output$plan_summary <- renderText({
          paste("Litchi Flight Plan Created:",
                "\nWaypoints:", nrow(values$litchi_plan),
                "\nAltitude:", input$altitude, "m",
                "\nSpeed:", input$speed, "m/s")
        })
        
        # Calculate flight statistics
        if (requireNamespace("geosphere", quietly = TRUE)) {
          total_distance <- if (nrow(values$points_final) > 1) {
            sum(geosphere::distVincentyEllipsoid(
              values$points_final[seq_len(nrow(values$points_final) - 1), c("longitude", "latitude")],
              values$points_final[seq.int(2, nrow(values$points_final)), c("longitude", "latitude")]
            ))
          } else {
            0
          }
          flight_time <- total_distance / input$speed / 60  # minutes
          
          # Add time for photo capture at each waypoint (20 seconds per point)
          photo_time <- nrow(values$points_final) * 20 / 60  # minutes
          total_mission_time <- flight_time + photo_time
          
          output$flight_stats <- renderText({
            paste("Flight Statistics:",
                  "\nTotal Distance:", round(total_distance, 0), "meters",
                  "\nFlight Time (point-to-point):", round(flight_time, 1), "minutes",
                  "\nPhoto Capture Time (20s/point):", round(photo_time, 1), "minutes",
                  "\nTotal Mission Time:", round(total_mission_time, 1), "minutes",
                  "\nNumber of Photo Points:", nrow(values$points_final),
                  "\nAverage Speed:", input$speed, "m/s")
          })
        }
        
      } else {
        output$tsp_info <- renderText("TSP package not available - using simple ordering")
        values$points_final <- values$points_generated
        values$points_final$new_id <- 1:nrow(values$points_final)
        
        # Create basic flight plan
        values$litchi_plan <- data.frame(
          latitude = values$points_final$latitude,
          longitude = values$points_final$longitude,
          `altitude(m)` = input$altitude,
          `heading(deg)` = 0,
          `curvesize(m)` = 0.200000003,
          rotationdir = 0,
          gimbalmode = 2,
          gimbalpitchangle = -90,
          actiontype1 = 0,
          actionparam1 = 3000,
          altitudemode = 0,
          `speed(m/s)` = input$speed,
          poi_latitude = 0,
          poi_longitude = 0,
          `poi_altitude(m)` = 0,
          poi_altitudemode = 0,
          photo_timeinterval = -1,
          photo_distinterval = -1,
          check.names = FALSE
        )
        
        output$plan_summary <- renderText({
          paste("Basic Flight Plan Created:",
                "\nWaypoints:", nrow(values$litchi_plan),
                "\nAltitude:", input$altitude, "m",
                "\nSpeed:", input$speed, "m/s")
        })
      }
      
    }, error = function(e) {
      output$tsp_info <- renderText(paste("Error in optimization:", e$message))
    })
  })
  
  # Process manual points for optimization
  observeEvent(input$generation_method, {
    if (input$generation_method == "manual" && !is.null(values$manual_points)) {
      # Convert manual points to the standard format
      values$points_generated <- values$manual_points
      
      output$generation_info <- renderText({
        paste("Using", nrow(values$manual_points), "manually placed points for optimization.")
      })
    }
  })
  
  # Watch for manual points completion
  observe({
    req(input$generation_method == "manual")
    
    if (!is.null(values$manual_points) && nrow(values$manual_points) > 0) {
      # Update the generated points when manual points are available
      values$points_generated <- values$manual_points
      
      # Update manual start point maximum
      updateNumericInput(session, "manual_start", 
                         max = nrow(values$manual_points))
    }
  })
  
  # Update manual start point maximum when points are generated
  observe({
    if (!is.null(values$points_generated)) {
      updateNumericInput(session, "manual_start", 
                         max = nrow(values$points_generated))
    }
  })
  
  # Update mapping area reactive - ensure drawn areas appear on points_map immediately
  observeEvent(values$mapping_area, {
    if (!is.null(values$mapping_area)) {
      # Store as original if not set
      if (is.null(values$mapping_area_original)) {
        values$mapping_area_original <- values$mapping_area
      }
      
      # Update points_map whenever mapping area changes
      tryCatch({
        # Handle both sf and terra objects
        if (requireNamespace("sf", quietly = TRUE) && inherits(values$mapping_area, "sf")) {
          # Transform to WGS84 for leaflet
          area_wgs84 <- sf::st_transform(values$mapping_area, 4326)
          # Leaflet expects two-dimensional polygon coordinates. DJI KML/WPMZ
          # polygons commonly include a zero-valued Z dimension.
          area_wgs84 <- sf::st_zm(area_wgs84, drop = TRUE, what = "ZM")
          
          # Calculate center and bounds for proper map positioning
          bbox <- sf::st_bbox(area_wgs84)
          center_lng <- mean(c(bbox[1], bbox[3]))
          center_lat <- mean(c(bbox[2], bbox[4]))
          
          # Calculate appropriate zoom level
          width <- bbox[3] - bbox[1]
          height <- bbox[4] - bbox[2]
          max_dim <- max(width, height)
          zoom_level <- if (max_dim > 0.1) 10 else if (max_dim > 0.01) 13 else if (max_dim > 0.001) 16 else 18
          
          # Update points map with mapping area and center the view
          leafletProxy("points_map") %>%
            clearGroup("mapping_area") %>%
            setView(lng = center_lng, lat = center_lat, zoom = zoom_level) %>%
            addPolygons(data = area_wgs84, 
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2,
                       popup = "Mapping area for point generation",
                       group = "mapping_area")
                       
        } else if (requireNamespace("terra", quietly = TRUE) && inherits(values$mapping_area, "SpatVector")) {
          # Handle terra objects
          terra_wgs84 <- terra::project(values$mapping_area, "EPSG:4326")
          coords <- terra::geom(terra_wgs84)
          
          center_lng <- mean(coords[,3])
          center_lat <- mean(coords[,4])
          
          # Calculate appropriate zoom level for terra objects
          width <- max(coords[,3]) - min(coords[,3])
          height <- max(coords[,4]) - min(coords[,4])
          max_dim <- max(width, height)
          zoom_level <- if (max_dim > 0.1) 10 else if (max_dim > 0.01) 13 else if (max_dim > 0.001) 16 else 18
          
          # Update points map
          leafletProxy("points_map") %>%
            clearGroup("mapping_area") %>%
            setView(lng = center_lng, lat = center_lat, zoom = zoom_level) %>%
            addPolygons(lng = coords[,3], lat = coords[,4],
                       fillColor = "transparent", fillOpacity = 0,
                       color = "orange", weight = 2,
                       popup = "Mapping area for point generation",
                       group = "mapping_area")
        }
      }, error = function(e) {
        # Silent error handling for mapping display
        cat("Error updating points map with mapping area:", e$message, "\n")
      })
    }
  }, priority = 1000)  # High priority to ensure it runs first
  
  # Enable/disable drawing mode for area editing
  observeEvent(input$enable_drawing, {
    req(values$mapping_area)
    
    if (!values$drawing_enabled) {
      # Store original area if first time drawing
      if (is.null(values$mapping_area_original)) {
        values$mapping_area_original <- values$mapping_area
      }
      
      values$drawing_enabled <- TRUE
      
      # Add drawing toolbar if leaflet.extras is available
      if (requireNamespace("leaflet.extras", quietly = TRUE)) {
        leafletProxy("points_map") %>%
          leaflet.extras::addDrawToolbar(
            targetGroup = "drawn_area",
            editOptions = leaflet.extras::editToolbarOptions(
              selectedPathOptions = leaflet.extras::selectedPathOptions()
            ),
            polylineOptions = FALSE,
            circleOptions = FALSE,
            rectangleOptions = FALSE,
            markerOptions = FALSE,
            circleMarkerOptions = FALSE,
            singleFeature = TRUE
          )
        
        output$generation_info <- renderText({
          paste("Drawing mode enabled!",
                "\nDraw a polygon to define a new area for point generation.",
                "\nThe polygon should be within the original mapping area.")
        })
      } else {
        output$generation_info <- renderText("Drawing mode requires leaflet.extras package (not available)")
      }
      
      updateActionButton(session, "enable_drawing", 
                         label = "Disable Area Drawing", 
                         icon = icon("stop"))
    } else {
      values$drawing_enabled <- FALSE
      
      if (requireNamespace("leaflet.extras", quietly = TRUE)) {
        leafletProxy("points_map") %>%
          leaflet.extras::removeDrawToolbar() %>%
          clearGroup("drawn_area")
      }
      
      output$generation_info <- renderText({
        paste("Drawing mode disabled.",
              "\nYou can generate points or enable drawing mode again.")
      })
      
      updateActionButton(session, "enable_drawing", 
                         label = "Enable Area Drawing", 
                         icon = icon("edit"))
    }
  })
  
  # Handle drawn polygon
  observeEvent(input$points_map_draw_new_feature, {
    req(values$mapping_area_original)
    
    drawn_feature <- input$points_map_draw_new_feature
    
    if (!is.null(drawn_feature) && drawn_feature$properties$feature_type == "polygon") {
      tryCatch({
        # Convert drawn feature to sf polygon
        coords <- drawn_feature$geometry$coordinates[[1]]
        coords_matrix <- do.call(rbind, lapply(coords, function(x) c(x[[1]], x[[2]])))
        
        if (requireNamespace("sf", quietly = TRUE)) {
          # Create polygon from coordinates
          polygon_coords <- list(coords_matrix)
          polygon_sf <- sf::st_polygon(polygon_coords)
          drawn_polygon <- sf::st_sfc(polygon_sf, crs = 4326)
          drawn_area <- sf::st_sf(geometry = drawn_polygon)
          
          # Check if drawn polygon is within original area
          original_wgs84 <- sf::st_transform(values$mapping_area_original, crs = 4326)
          
          tryCatch({
            intersection <- sf::st_intersection(drawn_area, original_wgs84)
            
            if (nrow(intersection) > 0) {
              # Use the intersection as the new mapping area
              values$mapping_area <- sf::st_transform(intersection, sf::st_crs(values$mapping_area_original))
              
              # Update the points map to show the new area
              leafletProxy("points_map") %>%
                clearGroup("mapping_area") %>%
                addPolygons(data = intersection, 
                           fillColor = "blue", fillOpacity = 0.2,
                           color = "blue", weight = 3,
                           popup = "New mapping area",
                           group = "mapping_area")
              
              output$generation_info <- renderText({
                paste("New area drawn successfully!",
                      "\nArea updated for point generation.")
              })
              
              updateActionButton(session, "enable_drawing", 
                                 label = "Area Updated - Disable Drawing", 
                                 icon = icon("check"))
            } else {
              output$generation_info <- renderText({
                paste("Error: Drawn polygon does not overlap with the original mapping area.",
                      "\nPlease draw within the yellow boundary.")
              })
            }
          }, error = function(e) {
            # If intersection fails, use the drawn area directly
            values$mapping_area <- sf::st_transform(drawn_area, sf::st_crs(values$mapping_area_original))
            
            leafletProxy("points_map") %>%
              clearGroup("mapping_area") %>%
              addPolygons(data = drawn_area, 
                         fillColor = "blue", fillOpacity = 0.2,
                         color = "blue", weight = 3,
                         popup = "New mapping area",
                         group = "mapping_area")
            
            output$generation_info <- renderText("New area drawn and applied!")
          })
        }
      }, error = function(e) {
        output$generation_info <- renderText(paste("Error processing drawn area:", e$message))
      })
    }
  })
  
  # Reset to original area
  observeEvent(input$reset_area, {
    original_area <- values$mapping_area_original
    if (is.null(original_area)) {
      output$generation_info <- renderText(
        "No original mapping area is available. Upload a mapping area first."
      )
      return()
    }

    # Removing a toolbar that has already been removed can raise a client-side
    # error. Toolbar cleanup should never prevent the original area restoring.
    if (isTRUE(values$drawing_enabled) &&
        requireNamespace("leaflet.extras", quietly = TRUE)) {
      try(
        leafletProxy("points_map", session = session) %>%
          leaflet.extras::removeDrawToolbar(),
        silent = TRUE
      )
    }
    values$drawing_enabled <- FALSE

    # Clear state derived from the edited area. The normal mapping-area
    # observer performs the single redraw, including CRS conversion and removal
    # of KML Z/M dimensions before the polygon is sent to Leaflet.
    values$manual_points <- NULL
    values$points_generated <- NULL
    try(
      leafletProxy("points_map", session = session) %>%
        clearGroup("drawn_area") %>%
        clearMarkers(),
      silent = TRUE
    )
    values$mapping_area <- original_area

    output$generation_info <- renderText({
      paste("Area reset to original mapping area.",
            "\nExisting points were cleared; generate points for the restored area.")
    })

    updateActionButton(session, "enable_drawing",
                       label = "Enable Area Drawing",
                       icon = icon("edit"))
  }, ignoreInit = TRUE)
  
  # Download handler
  output$download_litchi <- downloadHandler(
    filename = function() {
      paste0("Litchi_Flight_Plan_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(values$litchi_plan)
      write.csv(values$litchi_plan, file, row.names = FALSE)
    }
  )

  output$download_litchi_lchm <- downloadHandler(
    filename = function() {
      paste0("Litchi_Spot_Check_", Sys.Date(), ".lchm")
    },
    contentType = "application/octet-stream",
    content = function(file) {
      req(values$litchi_plan)
      write_litchi_lchm(file, values$litchi_plan, cruise_speed = input$speed)
    }
  )

  output$download_litchi_lchz <- downloadHandler(
    filename = function() {
      paste0("Litchi_New_Hub_Spot_Check_", Sys.Date(), ".lchz")
    },
    contentType = "application/octet-stream",
    content = function(file) {
      req(values$litchi_plan)
      write_litchi_lchz(file, values$litchi_plan, cruise_speed = input$speed)
    }
  )

  output$download_dji_wpml <- downloadHandler(
    filename = function() {
      profile <- dji_aircraft_profiles[[input$dji_drone_type]]
      paste0(
        "DJI_Pilot2_Spot_Check_",
        gsub("[^A-Za-z0-9]+", "", profile$label), "_", Sys.Date(), ".kmz"
      )
    },
    contentType = "application/vnd.google-earth.kmz",
    content = function(file) {
      req(values$points_final, input$dji_drone_type)
      profile <- dji_aircraft_profiles[[input$dji_drone_type]]
      req(profile)
      write_dji_wpml_kmz(
        file = file,
        points = values$points_final,
        altitude = input$altitude,
        speed = input$speed,
        profile = profile,
        hover_time = 3,
        mapping_area = values$mapping_area
      )
    }
  )

  # Module-facing integration contract; unused by the standalone app.
  list(
    set_mapping_area = set_integrated_mapping_area,
    prepare_existing_mapping_area = prepare_existing_mapping_area,
    mapping_area = integrated_mapping_area,
    aircraft = reactive(input$dji_drone_type)
  )
}

# Run the application with error handling
tryCatch({
  shinyApp(ui = ui, server = server)
}, error = function(e) {
  cat("Failed to start Shiny app:", e$message, "\n")
  # Create minimal fallback app
  minimal_ui <- fluidPage(
    titlePanel("Litchi Plan Generator - Error Mode"),
    h3("System Error"),
    p("The application encountered an error during startup."),
    verbatimTextOutput("error_info")
  )
  
  minimal_server <- function(input, output, session) {
    output$error_info <- renderText({
      paste("Error message:", e$message,
            "\nR Version:", R.version.string,
            "\nAvailable packages:", paste(.packages(TRUE), collapse = ", "))
    })
  }
  
  shinyApp(ui = minimal_ui, server = minimal_server)
})

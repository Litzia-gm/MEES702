install.packages(c(
  # Core Data & Web Tools
  "tidyverse",        # dplyr, ggplot2, tibble, readr, purrr
  "rvest",            # Web scraping
  "httr2",            # REST API queries
  
  # NetCDF & Distance Processing
  "ncdf4",            # Low-level NetCDF array slicing
  "geosphere",        # Geodesic distance calculations (distGeo)
  
  # Spatial Mapping & Cartography
  "sf",               # Simple Features spatial vector handling
  "ggspatial",        # Scale bar (km) and north arrow
  "rnaturalearth",    # Public domain country/state vector boundaries
  "rnaturalearthdata" # Supporting dataset for rnaturalearth
))

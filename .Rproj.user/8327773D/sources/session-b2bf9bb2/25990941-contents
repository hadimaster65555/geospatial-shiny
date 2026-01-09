# 1. Use the requested base image (supports ARM64/M1 natively)
FROM rocker/r-ver:4.5.2

# 2. Install system headers and tools required for build
# - cargo: Required to compile 'h3o' (Rust) from source on ARM64
# - libglpk-dev: Required for igraph/dependency resolution
# - libssl-dev, libcurl4-openssl-dev: Standard network/security libs
RUN apt-get update && apt-get install -y \
    cargo \
    libglpk-dev \
    libssl-dev \
    libcurl4-openssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

RUN install2.r --error pak

# 4. Set working directory
WORKDIR /app

# 5. Copy the application code
COPY app.R .
COPY uswtdb_V8_2_20251210.csv .

# 6. Install R dependencies
# 'pkg_sysreqs = TRUE' will automatically install the heavy geospatial 
# system libraries (GDAL, GEOS, PROJ) required by 'sf'
RUN R -e "pak::pak( \
    c('shiny', 'bslib', 'h3o', 'mapgl', 'sf', 'data.table', 'dplyr', 'viridisLite'), \
    ask = FALSE \
    )"

# 7. Expose the default Shiny port
EXPOSE 3838

# 8. Run the application
CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 3838)"]
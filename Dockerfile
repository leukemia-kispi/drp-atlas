# DRP Atlas: Shiny app served on port 3838
FROM rocker/r-ver:4.4.1

RUN apt-get update && apt-get install -y --no-install-recommends \
      libcurl4-openssl-dev libssl-dev libxml2-dev \
      libfontconfig1-dev libfreetype6-dev libharfbuzz-dev libfribidi-dev \
      libpng-dev libcairo2-dev libuv1-dev \
      fonts-liberation \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

# restore the locked package versions first so this layer is cached
COPY renv.lock renv.lock
RUN R -q -e 'install.packages("renv", repos = "https://cloud.r-project.org")' \
 && R -q -e 'renv::restore(library = .libPaths()[1], prompt = FALSE)'

# install the app package (including the versioned data board in inst/board)
COPY . /src
RUN R CMD INSTALL --no-test-load /src && rm -rf /src

EXPOSE 3838
CMD ["R", "-q", "-e", "shiny::runApp(drpatlas::run_app(), host = '0.0.0.0', port = 3838)"]

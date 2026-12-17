# Shiny app in a container:
#   docker build -t surveillance-app .
#   docker run --rm -p 3838:3838 surveillance-app
# then open http://localhost:3838
FROM rocker/shiny:4.3.3

RUN apt-get update && apt-get install -y --no-install-recommends pandoc libsqlite3-dev \
    && rm -rf /var/lib/apt/lists/*
RUN install2.r --error --skipinstalled shiny bslib plotly DT dplyr tidyr readr yaml \
    DBI RSQLite httr2 rmarkdown knitr ggplot2

WORKDIR /srv/app
COPY . .
RUN Rscript scripts/run_etl.R && chown -R shiny:shiny /srv/app

EXPOSE 3838
USER shiny
CMD ["R", "-e", "shiny::runApp('/srv/app', host = '0.0.0.0', port = 3838)"]

FROM rocker/shiny:4.6.1

RUN apt-get update \
 && apt-get install -y --no-install-recommends curl ca-certificates libcurl4-openssl-dev libssl-dev libxml2-dev \
 && rm -rf /var/lib/apt/lists/*

RUN install2.r --error --skipinstalled bsicons highcharter dplyr tidyr stringr readxl

RUN rm -rf /srv/shiny-server/*
COPY . /srv/shiny-server/
COPY server/shiny-server.conf /etc/shiny-server/shiny-server.conf

# Rebuild the data cache from the workbook at build time
RUN cd /srv/shiny-server \
 && Rscript -e 'library(dplyr); library(tidyr); library(stringr); library(readxl); source("R/data.R"); rebuild_cache()' \
 && chown -R shiny:shiny /srv/shiny-server

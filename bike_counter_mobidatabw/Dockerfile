# 1. Basis-Image von Rocker verwenden
#    (enthält bereits R, Shiny und die Build-Toolchain; Ubuntu 22.04 "jammy")
FROM rocker/shiny:latest

# 2. System-Bibliotheken
#    Diese .so-Dateien werden von curl/openssl/xml2 und den Schrift-Paketen
#    (systemfonts/textshaping/ragg, via plotly -> ggplot2) zur Laufzeit benötigt.
#    libgdal/geos/proj wurden entfernt — sie werden nur für 'sf' gebraucht, das
#    diese App nicht verwendet (Marker-Cluster kommen aus dem Basis-'leaflet').
RUN apt-get update && apt-get install -y --no-install-recommends \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    libpng-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libjpeg-dev \
    libtiff5-dev \
    && rm -rf /var/lib/apt/lists/*

# 3. R-Pakete als vorkompilierte BINARIES von Posit Package Manager installieren.
#    Das vermeidet das langsame/fehleranfällige Kompilieren aus dem Quellcode.
#    Entfernt gegenüber vorher: 'tidyverse' (Meta-Paket, zieht ggplot2/haven/...
#    nach) und 'leaflet.extras' (nicht verwendet). 'shiny' ist im Image bereits
#    vorhanden. Hinweis: 'jammy' an die Ubuntu-Version des Basis-Image anpassen
#    (jammy = 22.04, noble = 24.04, focal = 20.04).
RUN Rscript -e "options(repos = c(CRAN = 'https://packagemanager.posit.co/cran/__linux__/jammy/latest')); \
    install.packages(c( \
      'shinydashboard', 'shinycssloaders', 'leaflet', \
      'readr', 'dplyr', 'tidyr', 'lubridate', \
      'DT', 'plotly', 'httr', 'jsonlite', 'fresh' \
    ))"

# 3b. Installation verifizieren — Build SOFORT abbrechen, falls ein Paket fehlt
#     (install.packages() liefert sonst nur eine Warnung, keinen Fehlercode).
#     WICHTIG: Jedes Paket, das global.R per library() lädt, muss hier stehen.
RUN Rscript -e "pkgs <- c('shiny','shinydashboard','shinycssloaders','leaflet','readr','dplyr','tidyr','lubridate','DT','plotly','httr','jsonlite','fresh'); \
    miss <- pkgs[!pkgs %in% rownames(installed.packages())]; \
    if (length(miss)) stop('Fehlende Pakete: ', paste(miss, collapse = ', ')) else message('Alle Pakete OK')"

# 4. App-Code kopieren
COPY . /srv/shiny-server/app
WORKDIR /srv/shiny-server/app

COPY shiny-server.conf /etc/shiny-server/shiny-server.conf

# 5. Port freigeben
EXPOSE 3838

# 6. Startbefehl
CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/app', port = 3838, host = '0.0.0.0')"]
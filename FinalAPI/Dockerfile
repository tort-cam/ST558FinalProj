# start from the rstudio/plumber image
FROM rstudio/plumber

# install the linux libraries needed for plumber
RUN apt-get update -qq && apt-get install -y  \
    libssl-dev  \
    libpng-dev pandoc \
    libudunits2-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libssl-dev \
    libcurl4-openssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*
    
    
# install plumber, GGally
RUN R -e "install.packages(c('tidyverse', 'tidymodels', 'tree', 'RKaggle'))"

# copy myAPI.R from the current directory into the container
COPY plumber.R plumber.R

# open port to traffic
EXPOSE 8000

# when the container starts, start the myAPI.R script
ENTRYPOINT ["R", "-e", \
    "pr <- plumber::plumb('plumber.R'); pr$run(host='0.0.0.0', port=8000)"]

# start from the rstudio/plumber image
FROM --platform=linux/amd64 rstudio/plumber

# install the linux libraries needed for plumber and tidyverse/tidymodels
RUN apt-get update -qq && apt-get install -y \
    libssl-dev \
    libcurl4-gnutls-dev \
    libxml2-dev \
    libpng-dev \
    pandoc

# install R packages
RUN R -e "install.packages(c('tidyverse', 'tidymodels', 'ranger', 'rpart', 'plumber'))"

# copy data and plumber.R from the current directory into the container
COPY data/nc_census_pums.csv data/nc_census_pums.csv
COPY plumber.R plumber.R

# open port to traffic
EXPOSE 8000

# when the container starts, start the plumber.R script
ENTRYPOINT ["R", "-e", \
    "pr <- plumber::plumb('plumber.R'); pr$run(host='0.0.0.0', port=8000)"]
# Use official Shiny base image
FROM rocker/shiny:4.6

# Install system dependencies and apply security updates
RUN apt-get update && apt-get upgrade -y && apt-get install -y \
    --no-install-recommends \
    curl \
    libuv1-dev \
    libudunits2-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    && rm -rf /var/lib/apt/lists/*

# Create working directory
# Using /app instead of /home/shiny-app to avoid Azure App Service volume mounts
WORKDIR /app

# Copy renv metadata before application code so package restore remains cached
# when only the application changes.
COPY ./aqbat/renv.lock /app/renv.lock
COPY ./aqbat/renv /app/renv
COPY ./aqbat/.Rprofile /app/.Rprofile

# Install renv (cached separately from package restore for better cache reuse)
RUN R -e "install.packages('renv', repos='https://cloud.r-project.org')"

# Restore packages in a separate layer keyed by the lockfile and renv configuration.
RUN R -e "renv::restore()"

# Copy app files after restore so application edits do not invalidate package installation.
COPY ./aqbat/ /app/

# Expose Shiny default port
EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/app', port=3838, host='0.0.0.0')"]

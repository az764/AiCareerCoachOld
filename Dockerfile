FROM aicareer-base

# Set working directory
WORKDIR /app

# Copy the rest of the app (UI, server, DESCRIPTION, R/, etc.)
COPY . /app

# Install the app as a Golem package
RUN apt-get update && apt-get install -y xdg-utils
RUN R -e "renv::restore()"
RUN R -e "remotes::install_local(force = TRUE, upgrade = 'never')"

# Expose port
EXPOSE 3838

# Launch app
CMD R -e "AiCareerGolem::run_app()"

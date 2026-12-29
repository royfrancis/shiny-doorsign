FROM ghcr.io/rocker-org/shiny:4.6.2
LABEL Description="Docker image for shiny-doorsign"
LABEL authors="Roy Francis"
LABEL org.opencontainers.image.source="https://github.com/royfrancis/shiny-doorsign"
ARG QUARTO_VERSION="1.11.10"

RUN apt-get update \
    && apt-get upgrade -y \
    && apt-get install -y libxml2-dev libssl-dev libcurl4-openssl-dev libudunits2-dev libuv1-dev curl \
    && curl -o quarto-linux-amd64.deb -L https://github.com/quarto-dev/quarto-cli/releases/download/v${QUARTO_VERSION}/quarto-${QUARTO_VERSION}-linux-amd64.deb \
    && apt-get install -y ./quarto-linux-amd64.deb \
    && rm -rf ./quarto-linux-amd64.deb \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/* \
    && install2.r --error --skipinstalled bslib quarto markdown colourpicker shinyWidgets later promises processx yaml \
    && rm -rf /tmp/downloaded_packages

# the hosting platform expects the user shiny with id 999
RUN if [ "$(id -u shiny 2>/dev/null)" != "999" ]; then \
        if id shiny >/dev/null 2>&1; then userdel -r shiny; fi; \
        if id 999 >/dev/null 2>&1; then userdel -r "$(id -un 999)"; fi; \
        useradd -u 999 -m -s /bin/bash shiny; \
    fi

# the base image has example apps here
RUN rm -rf /srv/shiny-server/*
COPY --chown=shiny:shiny . /srv/shiny-server/app/
COPY shiny-server.config /etc/shiny-server/shiny-server.conf
RUN chown -R shiny:shiny /srv/shiny-server /var/lib/shiny-server /var/log/shiny-server

USER shiny

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]

# docker build --platform=linux/amd64 -t shiny-doorsign:latest .
# docker run --platform=linux/amd64 --rm -p 3838:3838 shiny-doorsign:latest

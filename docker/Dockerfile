# Prototype image for ampseqQC.
# Tag this image terra-prototype. Do not tag it latest.
# remotes::install_github("EPPIcenter/ampseq-qc") with no ref installs the
# default branch (main), not the package in this image.

FROM rocker/r-ver:4.4.2

LABEL org.opencontainers.image.source="https://github.com/EPPIcenter/ampseq-qc" \
      org.opencontainers.image.title="ampseqQC" \
      org.opencontainers.image.description="Prototype ampseqQC image. Tag terra-prototype. Not latest."

RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates \
      curl \
      libcurl4-openssl-dev \
      libssl-dev \
      libxml2-dev \
      libfontconfig1-dev \
      libharfbuzz-dev \
      libfribidi-dev \
      libfreetype6-dev \
      libpng-dev \
      libtiff5-dev \
      libjpeg-dev \
    && rm -rf /var/lib/apt/lists/*

ARG QUARTO_VERSION=1.6.42
ARG TARGETARCH=amd64
RUN case "$TARGETARCH" in \
      amd64) QUARTO_ARCH=linux-amd64 ;; \
      arm64) QUARTO_ARCH=linux-arm64 ;; \
      *) echo "Unsupported architecture: $TARGETARCH" >&2; exit 1 ;; \
    esac \
    && curl -fsSL -o /tmp/quarto.deb \
      "https://github.com/quarto-dev/quarto-cli/releases/download/v${QUARTO_VERSION}/quarto-${QUARTO_VERSION}-${QUARTO_ARCH}.deb" \
    && dpkg -i /tmp/quarto.deb \
    && rm /tmp/quarto.deb

RUN install2.r --error --skipinstalled \
      dplyr \
      ggbeeswarm \
      ggplot2 \
      kableExtra \
      knitr \
      plotly \
      purrr \
      readxl \
      rlang \
      tibble \
      tidyr \
      remotes

COPY . /src/ampseq-qc
RUN R -e 'remotes::install_local("/src/ampseq-qc", dependencies = FALSE, upgrade = "never", build_vignettes = FALSE)'

CMD ["R"]

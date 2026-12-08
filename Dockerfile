# Credit default risk Shiny app
#
# Build after running the pipeline (targets::tar_make()), which writes the
# data/ and models/ artefacts the app serves:
#   docker build --platform linux/amd64 -t creditriskshiny .
#   docker run --rm -p 3838:3838 creditriskshiny
# The app never trains models: it only reads the pinned model and the
# precomputed predictions and explanations copied in below.

# Pinned base image: R 4.6.2 on Ubuntu 26.04 (linux/amd64 only).
FROM rocker/shiny:4.6.2@sha256:9461798431d9bc25f8a54e175b28514a76e5bde525d76cf6acb587f5e190dd7b

# Posit Package Manager serves Linux binaries for this Ubuntu release, which
# makes the renv restore much faster than building from source.
ENV RENV_CONFIG_REPOS_OVERRIDE=https://p3m.dev/cran/__linux__/resolute/latest \
    RENV_CONFIG_INSTALL_VERBOSE=FALSE

# System libraries needed by the R packages (fonts and graphics for ggplot,
# TLS and XML for pins/vetiver dependencies, libuv for fs, GLPK for igraph).
# curl is used by HEALTHCHECK.
RUN apt-get update \
    && apt-get install -y --no-install-recommends \
       curl libcurl4-openssl-dev libssl-dev libxml2-dev libicu-dev zlib1g-dev \
       libfontconfig1-dev libfreetype-dev libharfbuzz-dev libfribidi-dev \
       libpng-dev libjpeg-dev libtiff-dev libwebp-dev libuv1-dev libglpk-dev \
    && rm -rf /var/lib/apt/lists/*

# Restore the locked versions of the app's runtime dependencies (the Imports
# of DESCRIPTION and their recursive dependencies) from renv.lock. Pipeline,
# test and lint tools in the lockfile are not needed in the image.
# renv.tar.exe = "" makes renv unpack with R's internal tar: GNU tar 1.35 on
# this Ubuntu release fails under amd64 emulation (Docker on Apple silicon)
# with "Cannot open: Function not implemented". It changes nothing else.
WORKDIR /build
COPY renv.lock DESCRIPTION ./
RUN R -q -e "install.packages('renv', repos = Sys.getenv('RENV_CONFIG_REPOS_OVERRIDE'))" \
    && R -q -e " \
      imports <- trimws(strsplit(read.dcf('DESCRIPTION', 'Imports')[1, 1], ',')[[1]]); \
      imports <- sub('[ (].*', '', imports); \
      options(renv.tar.exe = ''); \
      renv::restore(lockfile = 'renv.lock', library = .libPaths()[1], \
                    packages = imports, prompt = FALSE)" \
    && rm -rf /root/.cache/R /tmp/Rtmp*

# Install the app package itself.
COPY NAMESPACE LICENSE ./
COPY R ./R
COPY inst ./inst
RUN R CMD INSTALL --no-docs --no-multiarch --no-test-load . \
    && cd / && rm -rf /build

# Artefacts produced by the targets pipeline (see .dockerignore for the list).
WORKDIR /app
COPY data ./data
COPY models ./models
COPY reports ./reports
COPY MODEL_CARD.md ./
# Artefacts stay read-only; Shiny only needs a writable cache folder.
RUN mkdir -p /app/app_cache && chown shiny:shiny /app/app_cache

ENV CREDITRISK_ROOT=/app \
    GOLEM_CONFIG_ACTIVE=production

USER shiny
EXPOSE 3838

HEALTHCHECK --interval=30s --timeout=5s --start-period=60s --retries=3 \
  CMD curl -fsS http://localhost:3838/ > /dev/null || exit 1

CMD ["R", "-q", "-e", "shiny::runApp(creditriskshiny::run_app(), host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]

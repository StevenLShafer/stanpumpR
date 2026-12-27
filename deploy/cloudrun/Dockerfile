# The stanpumpR APIs as a container, for Google Cloud Run (docs/api-hosting.md).
# One plumber router serves every API (stanpumpR::apiRouter()): the Simulation
# API at /, the TCI API at /tci/v1, the gas engine's at /gas/v1 and therapeutic
# drug monitoring's at /tdm/v1.
#
# Build from the repository's root:
#   docker build -f deploy/cloudrun/Dockerfile --build-arg COMMIT=$(git rev-parse HEAD) -t stanpumpr-api .
#
# rocker/r2u installs CRAN packages as Ubuntu binaries with their system
# libraries, so the build compiles nothing.  The packages are the current
# CRAN versions, not renv.lock's: the lock is for the Shiny apps' host.
FROM rocker/r2u:24.04

WORKDIR /src

# The dependencies first, from DESCRIPTION alone, so that a change to the
# package's code does not install them again where layers are cached.
COPY DESCRIPTION ./
RUN Rscript -e 'install.packages(c("remotes", "plumber", "later"))' \
            -e 'remotes::install_deps(".", dependencies = c("Depends", "Imports"), upgrade = "never")' \
            -e 'stopifnot(requireNamespace("plumber", quietly = TRUE))'

# The package itself.  The commit is recorded as the DESCRIPTION's RemoteSha,
# which stanpumpRBuild() reads, so every /health says which code answers.
ARG COMMIT=""
COPY . .
RUN if [ -n "$COMMIT" ]; then printf 'RemoteSha: %s\n' "$COMMIT" >> DESCRIPTION; fi \
 && R CMD INSTALL --no-docs --no-multiarch . \
 && Rscript -e 'library(stanpumpR); stopifnot(is.function(apiRouter))' \
 && Rscript -e 'n <- stanpumpR:::digestIndexWrite("papers/digests", "/srv/digest-index.rds"); cat(n, "digest cards indexed\n"); stopifnot(n > 1000)' \
 && cd / && rm -rf /src
# The line before the last builds the digest cards' full index (R/digests.R):
# every card's header, open questions and text, for /digests/v1.  It is built
# here because the cards are not in the installed package.
ENV STANPUMPR_DIGEST_INDEX=/srv/digest-index.rds

# Cloud Run sends requests to $PORT (8080 unless set otherwise) and runs the
# container as whatever user it names; an API needs no root.
RUN useradd --create-home --shell /usr/sbin/nologin api
USER api
WORKDIR /home/api
# Cloud Run delivers at most 32 MiB of a response that is not streamed; a
# larger one is refused by the API with a message (apiLimitResponse()).
# One request may hold the process 55 seconds (apiTimeLimited()): R answers
# one request at a time, and Cloud Run ends a request at 120.
ENV PORT=8080 \
    STANPUMPR_API_MAX_RESPONSE_BYTES=30000000 \
    STANPUMPR_API_MAX_SECONDS=55
EXPOSE 8080
CMD ["Rscript", "-e", "stanpumpR::run_apis(host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '8080')))"]

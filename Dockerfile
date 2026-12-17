# syntax=docker/dockerfile:1
FROM rocker/rstudio:devel
LABEL maintainer='Lampros Mouselimis'

RUN export DEBIAN_FRONTEND=noninteractive; apt-get -y update && \
 apt-get install -y git-core pandoc libssl-dev libcurl4-openssl-dev && \
 apt-get install -y sudo && \
 apt-get install -y libarmadillo-dev && \
 apt-get install -y libblas-dev && \
 apt-get install -y liblapack-dev && \
 apt-get install -y libarpack++2-dev && \
 apt-get install -y gfortran  && \
 apt-get install -y libxml2-dev && \
 apt-get install -y libssh2-1-dev && \
 apt-get install -y zlib1g-dev && \
 R -e "install.packages('devtools', dependencies = TRUE, repos = 'https://cloud.r-project.org/')" && \
 R -e "install.packages(c( 'Rcpp', 'RcppArmadillo', 'testthat', 'covr', 'knitr', 'rmarkdown', 'remotes' ), repos =  'https://cloud.r-project.org/' )" && \
 apt-get autoremove -y && \
 apt-get clean && \
 rm -rf /var/lib/apt/lists/*

ADD http://www.random.org/strings/?num=10&len=8&digits=on&upperalpha=on&loweralpha=on&unique=on&format=plain&rnd=new uuid
ARG BUILD_DATE

RUN echo "$BUILD_DATE"
# GITHUB_PAT (the workflow's GITHUB_TOKEN, mounted only for this step) avoids GitHub's rate limit for calls without a token
RUN --mount=type=secret,id=github_pat GITHUB_PAT="$(cat /run/secrets/github_pat 2>/dev/null)" R -e "remotes::install_github('mlampros/KernelKnn', upgrade = 'always', dependencies = TRUE, repos = 'https://cloud.r-project.org/')"

ENV USER=rstudio

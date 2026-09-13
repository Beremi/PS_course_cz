# syntax=docker/dockerfile:1

# Exact R release and multi-architecture image digest. Versioned rocker/r-ver
# images use a dated Posit Package Manager snapshot for reproducible R packages.
ARG R_VERSION=4.5.3
FROM rocker/r-ver:${R_VERSION}@sha256:c3f39b365d1077fe24f8e9ab2742e352b6d3950897f51af1624a5bb5550c21c0

ARG DEBIAN_FRONTEND=noninteractive
ARG USERNAME=vscode
ARG USER_UID=1000
ARG USER_GID=${USER_UID}

ENV LANG=cs_CZ.UTF-8 \
    LC_ALL=cs_CZ.UTF-8 \
    PATH=/opt/jupyter/bin:${PATH} \
    OPENBLAS_NUM_THREADS=1 \
    OMP_NUM_THREADS=1 \
    MKL_NUM_THREADS=1

RUN apt-get update \
    && apt-get install --yes --no-install-recommends \
        ca-certificates curl git less locales python3 python3-venv sudo \
        libcurl4-openssl-dev libssl-dev libxml2-dev libfontconfig1-dev \
        libfreetype6-dev libjpeg-dev libpng-dev libtiff-dev libcairo2-dev \
        libicu-dev libzmq3-dev \
    && locale-gen cs_CZ.UTF-8 \
    && groupadd --gid "${USER_GID}" "${USERNAME}" \
    && useradd --uid "${USER_UID}" --gid "${USER_GID}" --create-home --shell /bin/bash "${USERNAME}" \
    && echo "${USERNAME} ALL=(root) NOPASSWD:ALL" > "/etc/sudoers.d/${USERNAME}" \
    && chmod 0440 "/etc/sudoers.d/${USERNAME}" \
    && python3 -m venv /opt/jupyter \
    && /opt/jupyter/bin/pip install --no-cache-dir jupyterlab==4.4.7 nbclient==0.10.2 \
    && install2.r --error --skipinstalled --ncpus 2 \
        dplyr tidyr ggplot2 readxl openxlsx writexl moments rstatix \
        binom BSDA EnvStats lawstat nortest \
        IRkernel languageserver lintr styler \
    && Rscript -e 'IRkernel::installspec(user = FALSE, name = "ir", displayname = "R 4.5")' \
    && rm -rf /tmp/downloaded_packages /tmp/* /var/lib/apt/lists/* \
    && chown -R "${USERNAME}:${USERNAME}" "/home/${USERNAME}"

# `fs`, loaded by languageserver for document synchronization, links to libuv.
RUN mkdir -p /var/lib/apt/lists/partial \
    && apt-get update \
    && apt-get install --yes --no-install-recommends libuv1t64 \
    && rm -rf /var/lib/apt/lists/*

# epiR also imports spatial and document packages; install their system libraries
# at build time so the teaching notebook needs no package installation.
RUN apt-get update \
    && apt-get install --yes --no-install-recommends \
        libudunits2-dev libgdal-dev libgeos-dev libproj-dev libabsl-dev \
        libharfbuzz-dev libfribidi-dev \
    && install2.r --error --skipinstalled --ncpus 2 epiR \
    && rm -rf /tmp/downloaded_packages /tmp/* /var/lib/apt/lists/*

USER ${USERNAME}
WORKDIR /workspaces/PS_course_cz

CMD ["sleep", "infinity"]

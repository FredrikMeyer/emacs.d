FROM debian:trixie-slim

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates emacs-nox git ripgrep fd-find \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --create-home tester

USER tester
ENV HOME=/home/tester
WORKDIR /home/tester

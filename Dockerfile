FROM ubuntu:24.04

RUN apt-get update && \
    DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      meson ninja-build gcc pkg-config gettext \
      libgtk-4-dev guile-3.0 guile-3.0-dev desktop-file-utils && \
    rm -rf /var/lib/apt/lists/*

WORKDIR /tmp/guidance
COPY . .
RUN meson setup --prefix=/usr _build && \
    meson compile -C _build && \
    meson install -C _build && \
    rm -rf /tmp/guidance

WORKDIR /
CMD ["bash"]

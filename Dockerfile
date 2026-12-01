# Guidance, built and installed, with what it was built from: the GTK 4
# and Guile development packages.  Published by
# .github/workflows/package.yml.
FROM ubuntu:24.04

# Links the published package to its repository on GitHub.
LABEL org.opencontainers.image.source="https://github.com/spk121/Guidance" \
      org.opencontainers.image.title="Guidance" \
      org.opencontainers.image.description="A graphical debugger for GNU Guile, with the GTK 4 and Guile development packages"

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

# A container has no graphics hardware, and GTK's OpenGL renderer in
# software draws through shared memory, which a container does not
# share with the X server outside it: the window came up black.
# Cairo draws without it.
ENV GSK_RENDERER=cairo

WORKDIR /
CMD ["bash"]

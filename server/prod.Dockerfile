FROM haskell:9.8.4-bullseye AS build
# Bullseye is past EOL: deb.debian.org still serves an index listing package
# versions whose .debs have been pruned from the pool, so installs 404 (notably
# python3.9, pulled in by lsb-release). Use the immutable snapshot the base
# image was built against, whose index and pool always agree. These lines ship
# commented out in the image's own sources.list.
#
# Staying on bullseye is deliberate. The runtime stage below is ubuntu:22.04
# (glibc 2.35); building on bookworm (glibc 2.36) would produce a binary that
# builds fine and then fails to start in production.
RUN sed -i \
        -e 's|^deb http://deb.debian.org|# deb http://deb.debian.org|' \
        -e 's|^# deb http://snapshot.debian.org|deb http://snapshot.debian.org|' \
        /etc/apt/sources.list \
    && echo 'Acquire::Check-Valid-Until "false";' > /etc/apt/apt.conf.d/99no-check-valid-until
# postgresql-libpq needs libpq >= 14.12; bullseye only has 13. apt.postgresql.org
# dropped bullseye (Release now 404s), so use the official PGDG archive. The
# archive keeps every version (including betas), so pin libpq to match the
# runtime stage's ubuntu:22.04 libpq5 (14.24); headers newer than the runtime
# library could reference symbols it lacks.
ARG LIBPQ_VERSION=14.24-1.pgdg11+2
RUN apt-get update -y \
    && apt-get install -y wget gnupg ca-certificates \
    && wget --quiet -O - https://www.postgresql.org/media/keys/ACCC4CF8.asc \
       | gpg --dearmor -o /usr/share/keyrings/pgdg.gpg \
    && echo "deb [signed-by=/usr/share/keyrings/pgdg.gpg] https://apt-archive.postgresql.org/pub/repos/apt bullseye-pgdg-archive main" \
       > /etc/apt/sources.list.d/pgdg.list \
    && apt-get update \
    && apt-get install -y libpq-dev=${LIBPQ_VERSION} libpq5=${LIBPQ_VERSION} pkg-config
RUN mkdir /opt/build
COPY galgagame.cabal stack.yaml /opt/build/
RUN cd /opt/build && stack install --only-dependencies --system-ghc
COPY . /opt/build
RUN cd /opt/build && stack install --system-ghc

FROM ubuntu:22.04
RUN apt-get update -y && apt-get install postgresql-client -y && apt-get install ca-certificates -y
RUN mkdir -p /opt/galgagame
WORKDIR /opt/galgagame
COPY --from=build /root/.local/bin/galgagame /opt/galgagame/galgagame
CMD ["/opt/galgagame/galgagame"]

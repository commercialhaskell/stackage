FROM ubuntu:26.04

ENV HOME=/home/stackage
ENV LANG=en_US.UTF-8

COPY docker/01-build-server.sh /tmp/01-build-server.sh
RUN /tmp/01-build-server.sh && rm /tmp/01-build-server.sh

COPY docker/02-apt-get-install.sh /tmp/02-apt-get-install.sh
RUN /tmp/02-apt-get-install.sh && rm /tmp/02-apt-get-install.sh

COPY docker/03-custom-install.sh /tmp/03-custom-install.sh
RUN /tmp/03-custom-install.sh && rm /tmp/03-custom-install.sh

COPY docker/04-cleanup.sh /tmp/04-cleanup.sh
RUN /tmp/04-cleanup.sh && rm /tmp/04-cleanup.sh

# Include file path
# (versions removed to prove that this should be dropped in the future)
ENV CPATH=/usr/lib/jvm/java-openjdk-amd64/include:/usr/lib/jvm/java-openjdk-amd64/include/linux:/usr/lib/llvm/include

# Download libtorch into mounted work volume (so that artifact is shared on rebuilds)
ENV LIBTORCH_HOME=/home/curators/work/libtorch

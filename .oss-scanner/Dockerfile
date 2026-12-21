FROM eclipse-temurin:17 AS jdk

# A smaller JDK: jmods is needed only for jlink, which is not used here
RUN rm -rf "$JAVA_HOME/jmods"

FROM almalinux:10-minimal

ENV LANG=C.UTF-8

ENV JAVA_HOME=/opt/java/openjdk
ENV PATH="${JAVA_HOME}/bin:${PATH}"

COPY --from=jdk $JAVA_HOME $JAVA_HOME

RUN <<END
  # Install packages
  set -euo pipefail
  microdnf -y install --setopt=install_weak_deps=0 --nodocs \
    procps git unzip which openssl tar gzip shadow-utils
  microdnf clean all
END

RUN <<END
  # Install sbt (same version and checksum as build-with-docker/Dockerfile)
  set -euo pipefail
  sbtVersion=1.12.15
  sbtSHA256=d8c215f47b879002a030f930410d83e9d138015362411f62e294c145b9f8a931
  mkdir --parents /opt/lib/sbt-$sbtVersion
  cd /root
  curl --location https://github.com/sbt/sbt/releases/download/v$sbtVersion/sbt-$sbtVersion.tgz \
       --output sbt.tgz
  echo "$sbtSHA256 sbt.tgz" | sha256sum --check
  tar xzf sbt.tgz --directory=/opt/lib/sbt-$sbtVersion --strip-components=1 \
      --exclude='sbt/bin/sbtn-*' sbt/
  rm sbt.tgz
  ln -snf /opt/lib/sbt-$sbtVersion/bin/sbt /usr/local/bin/sbt
END

COPY . /src
WORKDIR /src

# Download all dependencies and compile main and test sources.
# The security audit runs without Internet access.
RUN sbt -batch Test/compile

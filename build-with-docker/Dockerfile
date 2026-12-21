FROM eclipse-temurin:17 AS jdk

# A smaller JDK: jmods is needed only for jlink, which is not used here
RUN rm -rf "$JAVA_HOME/jmods"

FROM almalinux:10-minimal

ENV LANG=C.UTF-8

ENV JAVA_HOME=/opt/java/openjdk
ENV PATH="${JAVA_HOME}/bin:${PATH}"

COPY --from=jdk $JAVA_HOME $JAVA_HOME

# Own Docker image layer with downloaded microdnf metadata (may take several seconds)
RUN <<END
  # Install packages
  set -euo pipefail
  microdnf -y install --setopt=install_weak_deps=0 --nodocs \
    procps git unzip which sudo openssl tar gzip shadow-utils
  #microdnf -y install nodejs
  microdnf clean all
END

#RUN <<END
#  set -euo pipefail
#  microdnf -y install --setopt=install_weak_deps=0 --nodocs nodejs
#  microdnf clean all
#END

RUN <<END
  # Install sbt
  set -euo pipefail
  sbtVersion=1.12.15
  # Get a changed version's hash code with this command:
  # curl --silent --show-error --location https://github.com/sbt/sbt/releases/download/v1.12.15/sbt-1.12.15.tgz | sha256sum
  sbtSHA256=d8c215f47b879002a030f930410d83e9d138015362411f62e294c145b9f8a931
  mkdir --parents /opt/lib/sbt-$sbtVersion
  cd /root
  curl --location https://github.com/sbt/sbt/releases/download/v$sbtVersion/sbt-$sbtVersion.tgz \
       --output sbt.tgz
  echo "$sbtSHA256 sbt.tgz" | sha256sum --check
  # Exclude the native sbtn clients (about 160 MB), not used in a container build
  tar xzf sbt.tgz --directory=/opt/lib/sbt-$sbtVersion --strip-components=1 \
      --exclude='sbt/bin/sbtn-*' sbt/
  rm sbt.tgz
  ln -snf /opt/lib/sbt-$sbtVersion/bin/sbt /usr/local/bin/sbt
END

RUN <<END
  # Finish
  set -euo pipefail
  adduser --comment "JS7 build" --no-create-home build
  mkdir --parents /home/build/mount/{.cache,.ivy2,.npm,.sbt}
  ln -s /home/build/mount/{.cache,.ivy2,.npm,.sbt} /home/build/
  mkdir /home/build/js7
  chown -R build:build /home/build/
  # The container may run with any UID (docker run --user), so the volume must be writable for all
  chmod -R a+rwX /home/build/mount
END

# echo "build ALL=(ALL) NOPASSWD: ALL" >>/etc/sudoers

USER build
WORKDIR /home/build/js7

# Build the JS7 Engine (Controller, Director, Subagent, Proxy)

All you need is a Unix-like shell, Git and Docker (>= 23).

Tested on Almalinux with Bash and Docker. Other variants may work, too.


## Initially, clone the Git repository
First, change to a known directory where a subdirectory named `js7` containing the source code will be created.
Then do:
```
git clone https://github.com/sos-berlin/js7.git
cd js7  # the cloned project
```
The commands below assume that you have changed to this `js7` directory.
`build-with-docker/run` changes itself to its project directory

Now you have the newest snapshot of the main develepement branch.
The `version.sbt` file shows you the version.


## Build

```
build-with-docker/run sbt clean-pack
```
After some minutes you get the installation file `target/js7-install-VERSION.tgz`.
The first run will take longer, because it downloads the required third-party libraries to a Docker volume.

Alternatively, if you want to run the tests too, do a `clean-build`.
This will take a lot longer and requires a machine that is fully available to the build process.
```
build-with-docker/run sbt clean-build  # runs tests, too
```


## Result
When finishing, the build script lists which files it has newly generated:

* `target/js7-install-VERSION.tgz`, a simple JS7 Engine installation. It contains the files to run the JS7 JobScheduler.
* `target/js7-engine-VERSION.jar`, the JS7 Engine itself, also included in js7-install-VERSION.tgz.
* `target/js7-docker-VERSION.tgz`, a Docker example.

The jar files in `js7-install-VERSION.tgz` are used for Proxy, Controller, Director and Subagent.


## Switching to a specific version

To switch to a specific version, checkout a tag:
```
git checkout v2.9.2
```
Then build again.

## Switching to the newest snapshot of a version branch

To switch to the newest snapshot of the main development branch:
```
git checkout main
git pull --ff-only
```

To switch to the newest snapshot of an older version development branch:
```
git checkout release/2.8
git pull --ff-only
```
Then build again.

NOTE: Older versions have older versions of this build script which might not work in your environment.


## Sidenotes

### Used Docker resources

The build script creates these Docker resources:

* A Docker image `js7-builder`
* A Docker volume `js7-builder`, containing caches with the downloaded third-party libraries

These are kept to speed up future builds.
If you delete them, the next build will recreate them.
```
# Delete Docker image and volume
docker image rm js7-builder
docker volume rm js7-builder

# Maybe also, but read the doc!
docker image prune
```

### Possible errors

#### Conflict. The container name "/js7-builder" is already in use by container ...

The js7-builder container is still running
(sometimes, pressing Ctrl-C doesn't stop the container).
It can be stopped with this command:

docker stop js7-builder


#### Permission denied in the Docker volume

The container runs with your user ID (for example 501 on macOS), which differs from the user ID
the volume `js7-builder` was created with.
Therefore, the volume must be writable for all users.
`build-with-docker/run` ensures this each time it rebuilds the image (once per day).
If you still get `Permission denied` for a file below `/home/build/mount`, delete the volume and run again:
```
docker volume rm js7-builder
```

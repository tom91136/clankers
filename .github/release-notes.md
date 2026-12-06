## Running `v@VERSION@`

The image installs Node and the provider CLIs, then downloads the static `clankers-@VERSION@-linux-x86_64` binary from
this release.

Fetch the image files next to your `docker-compose.yml`:

```bash
mkdir -p clankers
for file in Dockerfile install-agents.sh; do
  curl -fsSL -o "clankers/$file" "https://github.com/tom91136/clankers/releases/download/v@VERSION@/$file"
done
```

Add the service:

```yaml
services:
  clankers:
    build:
      context: ./clankers
      args: { VERSION: "@VERSION@" }
    restart: unless-stopped
    ports: [ "8080:8080" ]
    volumes:
      - ./data/clankers:/app/data
```

Start it, then sign in to each account at `http://localhost:8080`:

```bash
docker compose up -d --build clankers
```

To upgrade, fetch the new image files, change `VERSION`, and run the same command. To update the provider CLIs alone,
run `docker compose build --no-cache clankers` first. The binary does not read the container's memory limit, so a
service with one needs `GC_MAXIMUM_HEAP_SIZE` in its `environment`, for example `256m`.

To run without a container, put the provider CLIs on the `PATH` and run `clankers-@VERSION@-linux-x86_64`, which needs
no libraries from the host. `clankers-@VERSION@.zip` is the JVM build: unzip it and run `bin/clankers` with JDK 25.
Accounts are stored in `./data` unless `CLANKERS_DATA_DIR` says otherwise.

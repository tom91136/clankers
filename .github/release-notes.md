## Running `v@VERSION@`

The image installs a JRE, Node, and the provider CLIs, then downloads `clankers-@VERSION@.zip` from this release.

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
run `docker compose build --no-cache clankers` first. JVM flags go in the service's `command`, for example
`command: [ "-J-Xmx1g" ]`, or in `JAVA_OPTS`.

To run without a container, install JDK 25 and the provider CLIs on the `PATH`, unzip `clankers-@VERSION@.zip`, and run
`bin/clankers`. Accounts are stored in `./data` unless `CLANKERS_DATA_DIR` says otherwise.

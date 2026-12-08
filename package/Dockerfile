FROM ubuntu:26.04 AS runtime

LABEL maintainer="Clankers AI Usage Tracker"
LABEL description="Unified AI Subscription Accounting & Kick Service with first-party agent CLIs (agy, claude, codex, opencode, command-code)"

ENV DEBIAN_FRONTEND=noninteractive \
    PATH="/root/.local/bin:/usr/local/bin:$PATH" \
    PORT=8080 \
    HOST=0.0.0.0 \
    CLANKERS_DATA_DIR=/app/data

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    curl \
    git \
    jq \
    unzip \
    python3 \
    && rm -rf /var/lib/apt/lists/*

RUN curl -fsSL https://deb.nodesource.com/setup_26.x | bash - && \
    apt-get install -y --no-install-recommends nodejs && \
    rm -rf /var/lib/apt/lists/*

COPY install-agents.sh /tmp/
RUN bash /tmp/install-agents.sh && rm -f /tmp/install-agents.sh

WORKDIR /app
VOLUME ["/app/data"]

EXPOSE 8080

# a release URL, or the name of a binary in the build context
FROM runtime AS server
ARG VERSION
ARG BIN=https://github.com/tom91136/clankers/releases/download/v$VERSION/clankers-$VERSION-linux-x86_64
ADD $BIN /clankers
RUN chmod 0755 /clankers

FROM runtime
COPY --from=server /clankers /usr/local/bin/clankers
ENTRYPOINT ["clankers"]

# Optional multi-arch OCI image (amd64 + arm64) compatible with podman and docker.
# Build: podman build -t disp-bench bench/suite
# Run:   podman run --rm -it -v "$PWD:/workspace" disp-bench
FROM ubuntu:24.04

ARG DEBIAN_FRONTEND=noninteractive
ARG RUST_TOOLCHAIN=stable
ARG ZIG_VERSION=latest

RUN apt-get update && apt-get install -y --no-install-recommends \
    binutils \
    ca-certificates \
    clang \
    curl \
    gcc \
    git \
    golang-go \
    ldc \
    lld \
    nodejs \
    ocaml \
    python-is-python3 \
    python3 \
    strace \
    tcc \
    util-linux \
    xz-utils \
  && rm -rf /var/lib/apt/lists/*

# Install Rust (minimal profile) into /opt so any non-root UID can invoke rustc/cargo.
ENV RUSTUP_HOME=/opt/rustup
RUN CARGO_HOME=/opt/cargo \
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs \
      | CARGO_HOME=/opt/cargo sh -s -- -y --profile minimal --default-toolchain "${RUST_TOOLCHAIN}" --no-modify-path \
  && chmod -R a+rX /opt/rustup /opt/cargo

# Install Zig from official release index (arch-aware: x86_64-linux / aarch64-linux).
RUN set -eux; \
    arch="$(uname -m)"; \
    case "${arch}" in \
      x86_64|aarch64) zig_target="${arch}-linux" ;; \
      *) echo "Unsupported architecture: ${arch}" >&2; exit 1 ;; \
    esac; \
    meta="$(python3 -c 'import json, sys, urllib.request; req_ver, target = sys.argv[1], sys.argv[2]; idx = json.loads(urllib.request.urlopen("https://ziglang.org/download/index.json", timeout=30).read()); ver = next(k for k in idx if k != "master") if req_ver == "latest" else req_ver; entry = idx.get(ver, {}).get(target); print(entry["tarball"] if entry else f"https://ziglang.org/download/{ver}/zig-{target}-{ver}.tar.xz"); print(entry.get("shasum", "") if entry else "")' "${ZIG_VERSION}" "${zig_target}")"; \
    url="$(printf '%s\n' "${meta}" | sed -n '1p')"; \
    sha="$(printf '%s\n' "${meta}" | sed -n '2p')"; \
    curl --proto '=https' --tlsv1.2 -sSfL "${url}" -o /tmp/zig.tar.xz; \
    if [ -n "${sha}" ]; then echo "${sha}  /tmp/zig.tar.xz" | sha256sum -c -; fi; \
    mkdir -p /opt/zig; \
    tar -xJf /tmp/zig.tar.xz --strip-components=1 -C /opt/zig; \
    rm -f /tmp/zig.tar.xz; \
    chmod -R a+rX /opt/zig

ENV PATH="/opt/cargo/bin:/opt/zig:${PATH}"

RUN useradd --create-home --shell /bin/bash bench \
  && mkdir -p /workspace \
  && chown bench:bench /workspace

USER bench
WORKDIR /workspace

CMD ["/bin/bash"]

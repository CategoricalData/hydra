#!/usr/bin/env bash
# Provision a Hydra devcontainer. Usage: post-create.sh [default|full]
#
# default: Stack, uv, and the Python head's environment (JDK and Python come from devcontainer features).
# full:    default plus sbt, the Clojure CLI, SBCL (+ cl-ppcre), Emacs and Guile, matching .github/workflows/ci.yml.
#
# This script deliberately does not build Hydra: the first `bin/sync.sh` compiles the Haskell kernel
# (under Stack) and takes a long time. See docs/contributor-setup.md#devcontainers-and-codespaces.
set -euo pipefail

TIER="${1:-default}"
case "$TIER" in
    default|full) ;;
    *) echo "Unknown tier: $TIER (expected 'default' or 'full')" >&2; exit 2 ;;
esac

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

export DEBIAN_FRONTEND=noninteractive
sudo apt-get update

# Packages Stack/GHC need to compile Haskell, plus tools the sync scripts use.
sudo apt-get install -y --no-install-recommends build-essential curl git libgmp-dev libtinfo-dev xz-utils zlib1g-dev

if [ "$TIER" = "full" ]; then
    # Same apt packages as the CI jobs for Common Lisp, Scheme and Emacs Lisp.
    sudo apt-get install -y --no-install-recommends cl-ppcre emacs-nox guile-3.0 rlwrap sbcl
fi

# Haskell Stack; it downloads the GHC that heads/haskell/stack.yaml selects on first use.
if ! command -v stack >/dev/null 2>&1; then
    curl -sSfL https://get.haskellstack.org/ | sh
fi

# uv, for the Python head.
if ! command -v uv >/dev/null 2>&1; then
    curl -LsSf https://astral.sh/uv/install.sh | sh
    sudo ln -sf "$HOME/.local/bin/uv" /usr/local/bin/uv
fi

# Python head environment (heads/python/.venv, put on PATH by devcontainer.json's remoteEnv).
(cd heads/python && uv sync --locked)

# Warm the Gradle distribution (the wrapper pins the version).
(cd heads/java && ./gradlew --version >/dev/null)

if [ "$TIER" = "full" ]; then
    # sbt: not in Ubuntu's repos; same signed apt repository as .github/actions/install-sbt.
    if ! command -v sbt >/dev/null 2>&1; then
        KEYID=2EE0EA64E40A89B84B2DF73499E82A75642AC823
        sudo install -m 0755 -d /etc/apt/keyrings
        curl -sSfL "https://keyserver.ubuntu.com/pks/lookup?op=get&options=mr&search=0x${KEYID}" \
            | sudo gpg --dearmor --yes -o /etc/apt/keyrings/sbt.gpg
        echo "deb [signed-by=/etc/apt/keyrings/sbt.gpg] https://repo.scala-sbt.org/scalasbt/debian all main" \
            | sudo tee /etc/apt/sources.list.d/sbt.list >/dev/null
        sudo apt-get update
        sudo apt-get install -y sbt
    fi

    # Clojure CLI (tools.deps): CI uses the latest release.
    if ! command -v clojure >/dev/null 2>&1; then
        tmp="$(mktemp -d)"
        curl -sSfL -o "$tmp/linux-install.sh" \
            https://github.com/clojure/brew-install/releases/latest/download/linux-install.sh
        chmod +x "$tmp/linux-install.sh"
        sudo "$tmp/linux-install.sh"
        rm -rf "$tmp"
    fi
fi

echo "Devcontainer ($TIER tier) ready. Verify with: bin/check-env.sh$([ "$TIER" = "full" ] && echo ' --full')"

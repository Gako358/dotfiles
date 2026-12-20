#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

echo "=== disk usage before cleanup ==="
df -h

sudo apt-get remove -y \
    '^llvm-.*' 'php.*' '^dotnet-.*' \
    azure-cli google-cloud-cli google-cloud-sdk \
    hhvm google-chrome-stable firefox powershell \
    mono-devel microsoft-edge-stable || true
sudo apt-get autoremove -y || true
sudo apt-get clean || true

sudo rm -rf /usr/share/dotnet /usr/local/lib/android /opt/ghc || true
sudo rm -rf /opt/hostedtoolcache /opt/microsoft || true
sudo rm -rf /usr/local/share/boost /usr/local/.ghcup || true
sudo rm -rf /usr/share/swift /usr/local/graalvm || true
sudo rm -rf /usr/local/share/chromium /usr/local/lib/node_modules || true
sudo rm -rf /usr/share/miniconda /usr/local/share/powershell || true
sudo rm -rf /usr/share/az_* "${AGENT_TOOLSDIRECTORY:-}" || true
sudo journalctl --vacuum-size=10M || true

sudo mkdir -p /nix /mnt/nix
sudo mount --bind /mnt/nix /nix
sudo chown -R runner:runner /nix

echo "=== disk usage after cleanup ==="
df -h

#!/bin/bash

set -euox pipefail

if [[ $EUID -ne 0 ]]; then
  exec sudo "$0" "$@"
fi

echo "==> system-cleanup çalıştırılıyor..."
./system-cleanup.sh

echo "==> Güncelleme başlıyor..."
systemd-inhibit --what=idle:sleep:handle-lid-switch --who="update" --why="pacman -Syu" \
  pacman -Syu

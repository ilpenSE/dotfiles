#!/bin/bash

set -euox pipefail

if [[ $EUID -ne 0 ]]; then
  exec sudo "$0" "$@"
fi

echo "==> Pacman cache temizleniyor..."
rm -rf /var/cache/pacman/pkg/*
paccache -rk1 || pacman -Sc --noconfirm

echo "==> BTRFS balance çalıştırılıyor..."
btrfs balance start -dusage=80 / || true

echo "==> Unallocated:"
btrfs filesystem usage /

echo "==> Yetim paketler temizleniyor..."
pacman -Rns $(pacman -Qdtq)

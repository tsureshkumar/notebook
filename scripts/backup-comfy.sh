#!/usr/bin/env bash
# Backup ComfyUI: everything not re-downloadable (git repo + custom_nodes) plus all models.
# Usage: ./backup-comfy.sh <DEST_DIR>
#   - Keeps existing comfy-backup-<date>.tar.gz in ~/ if already created (models tar is separate)
#   - Streams one tar.gz to DEST_DIR; verifies before reporting success
set -euo pipefail

SRC="$HOME/opensource/ComfyUI"
DEST="${1:?Usage: $0 <DEST_DIR>}"
DATE=$(date +%Y%m%d_%H%M%S)
OUT="$DEST/comfyui-full-backup-$DATE.tar.gz"

[ -d "$SRC" ] || { echo "ERROR: $SRC not found"; exit 1; }
mkdir -p "$DEST"

# Space check: tarball ~ source size (safetensors don't compress)
SRC_SIZE=$(du -sk "$SRC" | cut -f1)
FREE_K=$(df -k "$DEST" | awk 'NR==2{print $4}')
if [ "$FREE_K" -lt $((SRC_SIZE * 1024 / 1000)) ]; then
  echo "ERROR: Not enough space on $DEST. Need ~$((SRC_SIZE/1024/1024))G, free $((FREE_K/1024/1024))G"
  exit 1
fi

# Exclude re-downloadable git content: the repo itself and custom_nodes clones.
# Includes: models/, output/, input/, user/, workflows, config, DB.
tar czf "$OUT" -C "$(dirname "$SRC")" \
  --exclude='ComfyUI/custom_nodes' \
  --exclude='ComfyUI/.git' \
  --exclude='ComfyUI/__pycache__' \
  --exclude='ComfyUI/comfyui*.log' \
  ComfyUI

# Quick verify: list archive without extracting
echo "Verifying archive..."
gzip -t "$OUT" && tar tzf "$OUT" >/dev/null
echo "OK: $OUT ($(du -sh "$OUT" | cut -f1))"

# Also make sure the small personal-data backup exists
if ! ls "$HOME"/comfy-backup-*.tar.gz >/dev/null 2>&1; then
  echo "WARNING: personal-data tarball missing in ~ — run the earlier backup command."
fi
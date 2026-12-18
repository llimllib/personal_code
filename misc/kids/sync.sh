#!/usr/bin/env bash
# Sync the kids' practice apps to s3://llimllib/static/kids/
#
# Uploads only *.html and *.woff2 (skips notes, this script, dotfiles).
# Extra args go to s3cmd, e.g.:  ./sync.sh --dry-run
set -euo pipefail

cd "$(dirname "$0")"

s3cmd sync \
  --acl-public \
  --no-mime-magic \
  --guess-mime-type \
  --exclude '*' \
  --include '*.html' \
  --include '*.woff2' \
  "$@" \
  ./ s3://llimllib/static/kids/

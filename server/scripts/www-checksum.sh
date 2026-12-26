#!/bin/bash

# Records which make files and build script server/www was built from, so a
# deploy can refuse an old build. Usage: www-checksum.sh save|check|clear

set -eo pipefail

cd "$(dirname "$0")/.."

SAVED=.www-checksum

# macOS has shasum but no sha256sum.
if command -v sha256sum > /dev/null; then
  SHA="sha256sum"
else
  SHA="shasum -a 256"
fi

CURRENT=$(cat hedley/drupal-org.make hedley/drupal-org-core.make scripts/build | $SHA | cut -d ' ' -f 1)

case "$1" in
  save)
    echo "$CURRENT" > "$SAVED"
    ;;
  clear)
    rm -f "$SAVED"
    ;;
  check)
    if [ ! -f "$SAVED" ] || [ "$(cat "$SAVED")" != "$CURRENT" ]; then
      echo "server/www was not built from the current make files and build script. Run ./scripts/build in server/."
      exit 1
    fi
    ;;
  *)
    echo "Usage: $0 save|check|clear" >&2
    exit 2
    ;;
esac

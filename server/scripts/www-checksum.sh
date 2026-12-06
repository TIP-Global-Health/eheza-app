#!/bin/bash

# Records which make files server/www was built from, so a deploy can refuse
# an old build. Usage: www-checksum.sh save|check|clear

set -eo pipefail

cd "$(dirname "$0")/.."

SAVED=.www-checksum

current() {
  cat hedley/drupal-org.make hedley/drupal-org-core.make | sha256sum | cut -d ' ' -f 1
}

case "$1" in
  save)
    current > "$SAVED"
    ;;
  clear)
    rm -f "$SAVED"
    ;;
  check)
    if [ ! -f "$SAVED" ] || [ "$(cat "$SAVED")" != "$(current)" ]; then
      echo "server/www was not built from the current make files. Run ./scripts/build in server/."
      exit 1
    fi
    ;;
  *)
    echo "Usage: $0 save|check|clear" >&2
    exit 2
    ;;
esac

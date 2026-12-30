#!/usr/bin/env bash
set -e

# -------------------------------------------------- #
# Installing Profile.
# -------------------------------------------------- #
echo "Install Drupal."

echo composer_version: "2" > .ddev/config.local.yaml
cat .ddev/config.local.yaml.example >> .ddev/config.local.yaml
ddev restart || { ddev logs; exit 1; }

# DDEV only warns about a failed hook, so check that it installed the libraries.
if ! ddev exec test -f sites/all/vendor/autoload.php; then
  echo "The PHP libraries were not installed. See composer-install.sh in the log above."
  exit 1
fi

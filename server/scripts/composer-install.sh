#!/usr/bin/env bash

# ---------------------------------------------------------------------------- #
#
# Installs the PHP libraries at the versions of composer_manager/composer.lock.
#
# To change a library, see composer_manager/README.md.
#
# ---------------------------------------------------------------------------- #

set -e

cd "$(dirname "$0")/.."

COMPOSER_DIR=www/sites/default/files/composer

# Writes the composer.json there, from the composer.json files of the modules.
(cd www && drush composer-json-rebuild)

cp composer_manager/composer.lock "$COMPOSER_DIR"/composer.lock

# "composer install" accepts some outdated lock files, and the deploy does not.
if [ -z "$SKIP_LOCK_CHECK" ] && ! composer validate --no-check-publish --no-check-all -d "$COMPOSER_DIR"; then
  echo "composer_manager/composer.lock does not match the composer.json files. See composer_manager/README.md." >&2
  exit 1
fi

composer install --no-interaction -d "$COMPOSER_DIR"

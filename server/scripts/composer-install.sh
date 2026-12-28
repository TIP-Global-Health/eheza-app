#!/usr/bin/env bash

# ---------------------------------------------------------------------------- #
#
# Installs the PHP libraries at the versions of composer_manager/composer.lock.
#
# To change one, run "composer update" in the directory below and commit its
# composer.lock.
#
# ---------------------------------------------------------------------------- #

set -e

cd "$(dirname "$0")/.."

# The composer_manager module writes the composer.json here.
COMPOSER_DIR=www/sites/default/files/composer

cp composer_manager/composer.lock "$COMPOSER_DIR"/composer.lock
composer install --no-interaction -d "$COMPOSER_DIR"

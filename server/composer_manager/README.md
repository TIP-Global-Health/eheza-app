# PHP libraries

`composer.lock` holds the version of every PHP library. The modules ask for
libraries in their own `composer.json` files.

## Change a library

This example changes `twilio/sdk`. Open a shell with `ddev ssh`, then `cd ..` to
the `server` directory. Run `drush updb` first, since only the libraries of
enabled modules are read.

1. Edit the `composer.json` of the module that asks for the library.
2. Run `./scripts/composer-install.sh`. It stops, because the lock file is out of date.
3. Run `composer update --no-install twilio/sdk -d www/sites/default/files/composer`.
4. Run `cp www/sites/default/files/composer/composer.lock composer_manager/`.
5. Run `./scripts/composer-install.sh` again.
6. Commit the `composer.json` and `composer_manager/composer.lock`.

Name the library in step 3. A plain `composer update` stops on the security
advisory for `php-http/client-common`, whose fix needs PHP 8.1.

<?php

use Robo\Tasks;
use Symfony\Component\Yaml\Yaml;

/**
 * Robo commmands.
 */
class RoboFile extends Tasks {

  /**
   * How many times each post-deploy drush step is attempted.
   */
  const DEPLOY_STEP_ATTEMPTS = 3;

  /**
   * Seconds to wait before retrying a post-deploy drush step.
   *
   * Multiplied by the number of attempts already made, so each wait is longer
   * than the one before it.
   */
  const DEPLOY_STEP_RETRY_DELAY = 15;

  /**
   * Deploy to Pantheon.
   *
   * @param string $branchName
   *   The branch name to commit to. Default to master.
   *
   * @throws \Exception
   */
  public function deployPantheon($branchName = 'master') {
    $site = getenv('PANTHEON_NAME');
    if (!$site) {
      throw new Exception('Please specify PANTHEON_NAME in your DDEV local config, so it will be possible to resolve pantheon directory.');
    }

    $pantheonDirectory = '.pantheon-' . $site;

    $result = $this
      ->taskExec('git status -s -uno')
      ->printOutput(FALSE)
      ->run();

    if ($result->getMessage()) {
      $this->yell($result->getMessage());
      throw new Exception('The GitHub working directory is dirty. Please commit any pending changes or add to .gitignore.');
    }

    $result = $this
      ->taskExec("cd $pantheonDirectory && git status -s -uno")
      ->printOutput(FALSE)
      ->run();

    if ($result->getMessage()) {
      $this->yell($result->getMessage());
      throw new Exception('The Pantheon working directory is dirty. Please commit any pending changes or add to .gitignore.');
    }

    // Validate pantheon.upstream.yml.
    $pantheonConfig = $pantheonDirectory . '/pantheon.upstream.yml';
    if (!file_exists($pantheonConfig)) {
      throw new Exception("pantheon.upstream.yml is missing from the Pantheon directory ($pantheonDirectory)");
    }

    $yaml = Yaml::parseFile($pantheonConfig);
    if (empty($yaml['php_version'])) {
      throw new Exception("'php_version:' directive is missing from pantheon.upstream.yml in Pantheon directory ($pantheonDirectory)");
    }

    // The rsync below deletes from Pantheon whatever the local vendor tree
    // lacks, so a package left out locally disappears from the site.
    $this->assertVendorIsUpToDate('www/sites/default/files/composer');

    // The rsync below copies core and contrib as built locally, so an older
    // build would downgrade them on Pantheon.
    $result = $this
      ->taskExec('scripts/www-checksum.sh check')
      ->run();

    if (!$result->wasSuccessful()) {
      throw new Exception('The local www build does not match the make files and scripts/build.');
    }

    $result = $this
      ->taskExec("cd $pantheonDirectory && git checkout $branchName")
      ->printOutput(FALSE)
      ->run();

    if (!$result->wasSuccessful()) {
      throw new Exception("Specified branch $branchName does not exist.");
    }

    // Before the rsync, so that the tree is clean when it runs. Its own check,
    // because a pull fails for reasons that have nothing to do with the branch
    // existing - no network to the code server, no upstream, a conflict.
    $result = $this
      ->taskExec("cd $pantheonDirectory && git pull")
      ->run();

    if (!$result->wasSuccessful()) {
      throw new Exception("Failed to pull $branchName in the Pantheon directory ($pantheonDirectory)");
    }

    $rsyncExclude = [
      '.git',
      '.circleci',
      '.ddev',
      '.idea',
      '.pantheon',
      'sites/default',
      'pantheon.yml',
      'pantheon.upstream.yml',
      'client',
      'scalability-test',
      'infrastructure_setup',
    ];

    $rsyncExcludeString = '--exclude=' . implode(' --exclude=', $rsyncExclude);

    // Copy all files and folders of the Drupal installation.
    $server_sync_result = $this->_exec("rsync -az -q -L -K --delete $rsyncExcludeString www/. $pantheonDirectory")->getExitCode();
    if ($server_sync_result != 0) {
      throw new Exception('Failed to sync the server-side');
    }

    // Copy all the files and folders of the app.
    // Inside Docker, we do mount the client separately.
    $client_source = '/var/client';
    if (!file_exists($client_source)) {
      $client_source = '../client';
    }

    $client_sync_result = $this->_exec("rsync -az -q -L -K --delete $client_source/dist/. $pantheonDirectory/app")->getExitCode();
    if ($client_sync_result != 0) {
      throw new Exception('Failed to sync the client-side');
    }

    // We don't want to change Pantheon's git ignore, as we do want to commit
    // vendor and contrib directories.
    // @todo: Ignore it from rsync, but './.gitignore' didn't work.
    $this->_exec("cd $pantheonDirectory && git checkout .gitignore");

    $this->_exec("cd $pantheonDirectory && git status");

    $commitAndDeployConfirm = $this->confirm('Commit changes and deploy?', TRUE);
    if (!$commitAndDeployConfirm) {
      $this->say('Aborted commit and deploy, you can do it manually');

      // The Pantheon repo is dirty, so check if we want to clean it up before
      // exit.
      $cleanupPantheonDirectoryConfirm = $this->confirm("Revert any changes on $pantheonDirectory directory (i.e. `git checkout .`)?");
      if (!$cleanupPantheonDirectoryConfirm) {
        // Keep folder as is.
        return;
      }

      // We repeat "git clean" twice, as sometimes it seems that a single one
      // doesn't remove all directories.
      $this->_exec("cd $pantheonDirectory && git checkout . && git clean -fd && git clean -fd && git status");

      return;
    }

    // `git commit` exits non-zero when there is nothing to commit, which is an
    // ordinary case: re-running the deploy after fixing something on the
    // Pantheon side finds the rsync has produced no change. Push regardless -
    // an earlier run may have committed without getting as far as pushing.
    $push_status = $this->_exec("cd $pantheonDirectory && git add . && { git diff --cached --quiet || git commit -m 'Site update'; } && git push")->getExitCode();
    if ($push_status != 0) {
      throw new Exception('Failed to push to Pantheon');
    }

    $pantheonEnv = $branchName == 'master' ? 'dev' : $branchName;
    $this->deployPantheonSync($pantheonEnv, FALSE);
  }

  /**
   * Deploy site from one env to the other on Pantheon.
   *
   * @param string $env
   *   The environment to update.
   * @param bool $doDeploy
   *   Determine if a deploy should be done by terminus. That is, for example
   *   should TEST environment be updated from DEV.
   *
   * @throws \Exception
   *   If PANTHEON_NAME is not set, or any of the deploy steps failed.
   * @throws \Robo\Exception\TaskException
   */
  public function deployPantheonSync(string $env = 'test', bool $doDeploy = TRUE) {
    // Required, as deployPantheon() requires it. This used to fall back to a
    // constant naming another of our sites, so an unset variable deployed to
    // someone else's environment rather than failing.
    $pantheonName = getenv('PANTHEON_NAME');
    if (!$pantheonName) {
      throw new Exception('Please specify PANTHEON_NAME in your DDEV local config, so it is clear which site is being deployed to.');
    }

    $pantheonTerminusEnvironment = $pantheonName . '.' . $env;

    if ($doDeploy) {
      $result = $this
        ->taskExec("terminus env:deploy $pantheonTerminusEnvironment")
        ->run();

      if (!$result->wasSuccessful()) {
        throw new Exception("Failed to deploy the code to $pantheonTerminusEnvironment");
      }
    }

    $drushCommands = [
      'cc all',
      // A second cache-clear, because Drupal...
      'cc all',
      'updb -y',
      // Revert Features to code. This was a manual post-deploy step, which is
      // easy to forget and leaves config stale; run it here on every env, then
      // clear caches again so the reverted config takes effect.
      'fra -y',
      'cc all',
      'uli',
    ];

    foreach ($drushCommands as $drushCommand) {
      $this->drushOnPantheon($pantheonTerminusEnvironment, $drushCommand);
    }
  }

  /**
   * Runs a drush command on a Pantheon environment, retrying if it is killed.
   *
   * The post-deploy cache rebuild is the memory peak of a deploy. A `cc all`
   * only empties the cache tables; the next bootstrap is what rebuilds the code
   * registry, menu router and plugin caches from cold, and after a large code
   * change that rebuild can take the appserver container over its memory limit.
   * The kernel then kills drush, which reports exit 137 with no output of its
   * own. The pressure is transient, so the same command succeeds a moment
   * later, once memory has been reclaimed and with whatever the killed run
   * managed to rebuild already in place.
   *
   * Most of these steps can simply be run again: `cc all` and `fra -y` are
   * idempotent, and `uli` just mints another login link. `updb -y` is the one
   * to watch. An update hook is recorded as run only once it finishes, so a
   * hook killed part-way is never recorded and the retry runs it from the
   * start - and update hooks are not written to be idempotent. Read the update
   * output before trusting a retried `updb -y`.
   *
   * @param string $environment
   *   The Pantheon environment to run on, as `<site>.<env>`.
   * @param string $drushCommand
   *   The drush command with its arguments, for example `updb -y`.
   *
   * @throws \Exception
   *   If the command still fails on the last attempt.
   * @throws \Robo\Exception\TaskException
   */
  protected function drushOnPantheon(string $environment, string $drushCommand) {
    for ($attempt = 1; $attempt <= self::DEPLOY_STEP_ATTEMPTS; $attempt++) {
      $result = $this
        ->taskExec("terminus remote:drush $environment -- $drushCommand")
        ->run();

      if ($result->wasSuccessful()) {
        return;
      }

      if ($attempt == self::DEPLOY_STEP_ATTEMPTS) {
        break;
      }

      // Wait longer after each failure, to give the appserver more room to
      // reclaim memory before the next attempt loads it again.
      $delay = $attempt * self::DEPLOY_STEP_RETRY_DELAY;
      $this->say("`drush $drushCommand` failed on $environment with exit code {$result->getExitCode()}. Retrying in $delay seconds ($attempt of " . self::DEPLOY_STEP_ATTEMPTS . " attempts used).");
      sleep($delay);
    }

    throw new Exception("`drush $drushCommand` failed on $environment on each of the " . self::DEPLOY_STEP_ATTEMPTS . ' attempts. The environment is on the new code, but this step and the ones after it have not run.');
  }

  /**
   * Checks that the vendor tree holds the committed versions.
   *
   * An old composer.lock makes `composer install` skip or downgrade packages
   * changed in composer.json since.
   *
   * @param string $composerDirectory
   *   The directory holding the composer.json that composer_manager builds.
   *
   * @throws \Exception
   *   If composer.lock is not the committed one or is older than composer.json,
   *   or an install would change the vendor tree.
   */
  protected function assertVendorIsUpToDate(string $composerDirectory) {
    $sameLock = $this
      ->taskExec("cmp composer_manager/composer.lock $composerDirectory/composer.lock")
      ->run();
    if (!$sameLock->wasSuccessful()) {
      throw new Exception("$composerDirectory/composer.lock is not the committed composer_manager/composer.lock. Run `scripts/composer-install.sh`.");
    }

    // Fails when composer.lock was made before the last composer.json change.
    $validate = $this
      ->taskExec("cd $composerDirectory && composer validate --no-check-publish --no-check-all 2>&1")
      ->printOutput(FALSE)
      ->run();

    // Lists what an install would change, including package files missing
    // from disk; an up-to-date vendor tree needs nothing.
    $dryRun = $this
      ->taskExec("cd $composerDirectory && composer install --dry-run --no-interaction 2>&1")
      ->printOutput(FALSE)
      ->run();

    if ($validate->wasSuccessful() && $dryRun->wasSuccessful() && strpos($dryRun->getMessage(), 'Nothing to install, update or remove') !== FALSE) {
      return;
    }

    // A failed command already printed its output, but a dry run that would
    // install something succeeds, so show what it would do.
    if ($dryRun->wasSuccessful()) {
      $this->say($dryRun->getMessage());
    }
    throw new Exception("The vendor tree does not match $composerDirectory/composer.json, and the deploy would copy it to Pantheon. Run `scripts/composer-install.sh`. If that does not help, composer_manager/composer.lock is out of date.");
  }

  /**
   * Generates log of changes since the given tag.
   *
   * @param string|null $tag
   *   The git tag to compare since. Usually the tag from the previous release.
   *   If you're releasing for example 1.0.2, then you should get changes since
   *   1.0.1, so $tag = 1.0.1. Omit for detecting the last tag automatically.
   *
   * @throws \Exception
   */
  public function generateReleaseNotes($tag = NULL) {
    // Check if the specified tag exists or not.
    if (!empty($tag)) {
      $result = $this->taskExec("git tag | grep \"$tag\"")
        ->printOutput(FALSE)
        ->run()
        ->getMessage();
      if (empty($result)) {
        $this->say('The specified tag does not exist: ' . $tag);
      }
    }

    if (empty($result)) {
      $latest_tag = $this->taskExec("git tag --sort=version:refname | tail -n1")
        ->printOutput(FALSE)
        ->run()
        ->getMessage();
      if (empty($latest_tag)) {
        throw new Exception('There are no tags in this repository.');
      }
      if (!$this->confirm("Would you like to compare from the latest tag: $latest_tag?")) {
        $this->say("Specify the tag as an argument");
        exit(1);
      }
      $tag = $latest_tag;
    }

    // Detect organization / repository name from git remote.
    $remote = $this->taskExec("git remote get-url origin")
      ->printOutput(FALSE)
      ->run()
      ->getMessage();

    // Matches "git@github.com:ORG/REPO.git", "https://github.com/ORG/REPO.git"
    // and "ssh://git@github.com:22/ORG/REPO"; a remote on another host matches
    // nothing.
    if (preg_match('#(?:^|[@/])github\.com(?::\d+/|[:/])([^/]+)/([^/]+?)(?:\.git)?/?$#i', trim($remote), $matches)) {
      $github_org = $matches[1];
      $github_project = $matches[2];
    }

    if (!isset($github_org) || !isset($github_project)) {
      $this->say('No GitHub project or GitHub organization found, so not trying to fetch details from GitHub API.');
    }

    // This is the heart of the release notes, the git history, we get all the
    // merge commits since the specified last version and later on we parse
    // the output. Optionally we enrich it with metadata from GitHub REST API.
    $log = $this->taskExec("git log --merges --pretty=format:'%s¬¬|¬¬%b' $tag..")->printOutput(FALSE)->run()->getMessage();
    $lines = explode("\n", $log);

    $this->say('Copy release notes below');

    $this->printReleaseNotesTitle('Changelog');

    $pull_requests_per_issue = [];
    $no_issue_lines = [];
    $contributors = [];
    $issue_titles = [];
    $additions = 0;
    $deletions = 0;
    $changed_files = 0;

    foreach ($lines as $line) {
      $log_messages = explode("¬¬|¬¬", $line);
      $pr_matches = [];
      preg_match_all('/Merge pull request #([0-9]+)/', $line, $pr_matches);

      if (count($log_messages) < 2) {
        // No log message at all, not meaningful for changelog.
        continue;
      }

      if (!isset($pr_matches[1][0])) {
        // Could not detect PR number.
        continue;
      }

      $log_messages[1] = trim($log_messages[1]);
      if (empty($log_messages[1])) {
        // Whitespace-only log message, not meaningful for changelog.
        continue;
      }
      $pr_number = $pr_matches[1][0];
      if (isset($github_org)) {
        $pr_details = $this->githubApiGet("repos/$github_org/$github_project/pulls/$pr_number");
        if (!empty($pr_details->user)) {
          $contributors[] = '@' . $pr_details->user->login;
          $additions += $pr_details->additions;
          $deletions += $pr_details->deletions;
          $changed_files += $pr_details->changed_files;
        }
      }

      // The issue number is a required part of the branch name,
      // So usually we can grab it from the log too, but that's optional
      // If we cannot detect it, we still print a less verbose changelog line.
      $issue_matches = [];
      preg_match_all('!from [a-zA-Z-_0-9]+/([0-9]+)!', $line, $issue_matches);

      if (isset($issue_matches[1][0])) {
        $issue_number = $issue_matches[1][0];
        if (!isset($issue_titles[$issue_number]) && isset($github_org)) {
          $issue_details = $this->githubApiGet("repos/$github_org/$github_project/issues/$issue_number");
          if (!empty($issue_details->title)) {
            $issue_titles[$issue_number] = $issue_details->title;
            $contributors[] = '@' . $issue_details->user->login;
          }
        }

        if (isset($issue_titles[$issue_number])) {
          $issue_line = "- {$issue_titles[$issue_number]} (#{$issue_number})";
        }
        else {
          $issue_line = "- Issue #{$issue_number}";
        }
        if (!isset($pull_requests_per_issue[$issue_line])) {
          $pull_requests_per_issue[$issue_line] = [];
        }
        $pull_requests_per_issue[$issue_line][] = "  - {$log_messages[1]} (#{$pr_matches[1][0]})";
      }
      else {
        $no_issue_lines[] = "- {$log_messages[1]} (#$pr_number)";
      }
    }

    foreach ($pull_requests_per_issue as $issue_line => $pr_lines) {
      print $issue_line . "\n";
      foreach ($pr_lines as $pr_line) {
        print $pr_line . "\n";
      }
    }

    $this->printReleaseNotesSection('', $no_issue_lines);

    if (isset($github_org)) {
      $contributors = array_unique($contributors);
      sort($contributors);
      $this->printReleaseNotesSection('Contributors', $contributors);

      $this->printReleaseNotesSection('Code statistics', [
        "Lines added: $additions",
        "Lines deleted: $deletions",
        "Files changed: $changed_files",
      ]);
    }
  }

  /**
   * Print a section for the release notes.
   *
   * @param string $title
   *   Section title.
   * @param array $lines
   *   Bulletpoints.
   */
  protected function printReleaseNotesSection(string $title, array $lines) {
    if (!empty($title)) {
      $this->printReleaseNotesTitle($title);
    }
    foreach ($lines as $line) {
      if (substr($line, 0, 1) == '-') {
        print "$line\n";
      }
      else {
        print "- $line\n";
      }
    }
  }

  /**
   * Print a title for the release notes.
   *
   * @param string $title
   *   Section title.
   */
  protected function printReleaseNotesTitle($title) {
    echo "\n\n## $title\n";
  }

  /**
   * Performs a GET request towards GitHub API using personal access token.
   *
   * @param string $path
   *   Resource/path to GET.
   *
   * @return mixed|null
   *   Decoded response or NULL.
   *
   * @throws \Exception
   */
  protected function githubApiGet($path) {
    $token = getenv('GITHUB_ACCESS_TOKEN');
    $username = getenv('GITHUB_USERNAME');
    if (empty($token)) {
      throw new Exception('Specify the personal access token in GITHUB_ACCESS_TOKEN environment variable before invoking the release notes generator in order to be able to fetch details of issues and pull requests');
    }
    if (empty($username)) {
      throw new Exception('Specify the GitHub username in GITHUB_USERNAME environment variable before invoking the release notes generator in order to be able to fetch details of issues and pull requests');
    }
    // We might not have a sane Drupal instance, let's not rely on Drupal API
    // to generate release notes.
    $ch = curl_init('https://api.github.com/' . $path);
    curl_setopt($ch, CURLOPT_USERAGENT, 'Drupal Starter Release Notes Generator');
    curl_setopt($ch, CURLOPT_USERPWD, $username . ":" . $token);
    curl_setopt($ch, CURLOPT_TIMEOUT, 30);
    curl_setopt($ch, CURLOPT_RETURNTRANSFER, TRUE);
    $result = curl_exec($ch);
    curl_close($ch);
    return empty($result) ? NULL : json_decode($result);
  }

  /**
   * Generates the demographics report.
   */
  public function reportDemographics($limit_date = NULL, $region = NULL) {
    if (empty($limit_date)) {
      $limit_date = date('Y-m-d');
    }
    $this->_exec("cd /var/www/html/server/www && drush scr profiles/hedley/modules/custom/hedley_admin/scripts/generate-demographics-report.php --limit_date=$limit_date --region=$region");
  }

  /**
   * Generates the demographics report.
   */
  public function reportDemographicsHc($limit_date = NULL, $region = NULL) {
    if (empty($limit_date)) {
      $limit_date = date('Y-m-d');
    }
    $this->_exec("cd /var/www/html/server/www && drush scr profiles/hedley/modules/custom/hedley_admin/scripts/generate-demographics-hc-report.php --limit_date=$limit_date --region=$region");
  }

  /**
   * Generates the acute illness report.
   */
  public function reportAcuteIllness($start_date = NULL, $end_date = NULL, $region = NULL) {
    $this->_exec("cd /var/www/html/server/www && drush scr profiles/hedley/modules/custom/hedley_admin/scripts/generate-acute-illness-report.php --start_date=$start_date --end_date=$end_date --region=$region");
  }

  /**
   * Generates the ANC report.
   */
  public function reportAnc($limit_date = NULL) {
    if (empty($limit_date)) {
      $limit_date = date('Y-m-d');
    }
    $this->_exec("cd /var/www/html/server/www && drush scr profiles/hedley/modules/custom/hedley_admin/scripts/generate-anc-report.php --limit_date=$limit_date");
  }

  /**
   * Generates the pregnancy report.
   */
  public function reportPregnancy($limit_date = NULL) {
    if (empty($limit_date)) {
      $limit_date = date('Y-m-d');
    }
    $this->_exec("cd /var/www/html/server/www && drush scr profiles/hedley/modules/custom/hedley_admin/scripts/generate-closed-pregnancies-report.php --limit_date=$limit_date");
  }

}

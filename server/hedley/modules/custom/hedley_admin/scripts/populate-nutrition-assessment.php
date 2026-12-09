<?php

/**
 * @file
 * Copies the assessment from Follow Up to Nutrition measurement.
 *
 * Covers group and individual Nutrition, and Well Child.
 *
 * Execution:
 *   drush scr profiles/hedley/modules/custom/hedley_admin/scripts/populate-nutrition-assessment.php.
 *
 * To resume, pass the --type and --nid it printed.
 */

if (!drupal_is_cli()) {
  // Prevent execution from browser.
  return;
}

// Get the number of nodes to be processed.
$batch = drush_get_option('batch', 50);

// Get allowed memory limit.
$memory_limit = drush_get_option('memory_limit', 800);

$types = ['follow_up', 'nutrition_follow_up', 'well_child_follow_up'];
$start_type = drush_get_option('type', $types[0]);
if (!in_array($start_type, $types)) {
  drush_print("Unknown type $start_type.");
  return;
}
$types = array_slice($types, array_search($start_type, $types));
// The given node ID applies only to the type the run starts with.
$start_nid = drush_get_option('nid', 0);

foreach ($types as $type) {
  $nid = $type == $start_type ? $start_nid : 0;

  $base_query = base_query_for_bundle($type);
  $count_query = clone $base_query;
  $count_query->propertyCondition('nid', $nid, '>');
  $count = $count_query->count()->execute();

  if ($count == 0) {
    drush_print("There are no nodes of type $type in DB.");
    continue;
  }

  drush_print('');
  drush_print("$count nodes of type $type located.");
  drush_print('');

  $processed = $updated = 0;
  while (TRUE) {
    // Free up memory.
    drupal_static_reset();

    $query = clone $base_query;
    if ($nid) {
      $query->propertyCondition('nid', $nid, '>');
    }

    $result = $query
      ->range(0, $batch)
      ->execute();

    if (empty($result['node'])) {
      // No more items left.
      break;
    }

    $ids = array_keys($result['node']);
    $nodes = node_load_multiple($ids);
    foreach ($nodes as $node) {
      $nutrition_id = hedley_admin_copy_follow_up_assessment($node);
      if ($nutrition_id) {
        $updated++;
        wlog("Follow Up ID: $node->nid => Nutrition ID: $nutrition_id");
      }
    }

    $nid = end($ids);

    if (round(memory_get_usage() / 1048576) >= $memory_limit) {
      drush_print(dt('Stopped before out of memory. Resume with --type=@type --nid=@nid', ['@type' => $type, '@nid' => $nid]));
      return;
    }

    $count = count($ids);
    $processed += $count;
    drush_print("$processed nodes processed.");
  }

  drush_print('');
  drush_print("Updated Assessment for $updated nodes from $type.");
  drush_print('');
}

/**
 * Generate base query.
 */
function base_query_for_bundle($bundle) {
  $base_query = hedley_general_create_entity_field_query_excluding_deleted();
  $base_query
    ->entityCondition('entity_type', 'node')
    ->propertyCondition('type', $bundle)
    ->propertyCondition('status', NODE_PUBLISHED)
    ->propertyOrderBy('nid');

  return $base_query;
}

/**
 * Prints log based on verbosity option.
 */
function wlog($message) {
  // Get the option that will determine if output should be verbose or not.
  $verbose = drush_get_option('verbose', FALSE);

  if ($verbose !== FALSE) {
    drush_print($message);
  }
}

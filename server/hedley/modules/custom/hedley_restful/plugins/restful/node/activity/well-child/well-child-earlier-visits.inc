<?php

/**
 * @file
 * Restful plugin.
 */

$plugin = array(
  'label' => t('Well Child Earlier Visits'),
  'resource' => 'well-child-earlier-visits',
  'name' => 'well-child-earlier-visits',
  'entity_type' => 'node',
  'bundle' => 'well_child_earlier_visits',
  'description' => t('Exports the Well Child Earlier Visits bundle.'),
  'class' => 'HedleyRestfulWellChildEarlierVisits',
  'authentication_types' => TRUE,
);

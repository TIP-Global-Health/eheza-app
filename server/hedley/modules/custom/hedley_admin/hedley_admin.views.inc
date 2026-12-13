<?php

/**
 * @file
 * Define some calculated fields.
 */

/**
 * Define custom fields for views.
 */
function hedley_admin_views_data() {
  $data = [];

  $data['node']['zscore_wfa'] = [
    'title' => t('ZScore WFA'),
    'help' => t('Virtual field for WFA ZScore'),
    'field' => [
      'handler' => 'HedleyAdminZscoreWFA',
    ],
  ];

  $data['node']['zscore_lhfa'] = [
    'title' => t('ZScore LHFA'),
    'help' => t('Virtual field for LHFA ZScore'),
    'field' => [
      'handler' => 'HedleyAdminZscoreLHFA',
    ],
  ];

  // Reads the column itself, so an aggregated date shows even when the row's
  // first node is not a session.
  $data['field_data_field_scheduled_date']['scheduled_date_column'] = [
    'title' => t('Scheduled date (column)'),
    'help' => t('The scheduled start date, read from its column.'),
    'real field' => 'field_scheduled_date_value',
    'field' => [
      'handler' => 'HedleyAdminScheduledDateColumn',
      'click sortable' => TRUE,
    ],
  ];

  return $data;
}

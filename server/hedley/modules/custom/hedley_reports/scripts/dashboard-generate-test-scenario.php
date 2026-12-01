<?php

/**
 * @file
 * Generates a known scenario for checking the HealthyStart dashboards.
 *
 * Execution: drush scr
 *   profiles/hedley/modules/custom/hedley_reports/scripts/dashboard-generate-test-scenario.php.
 *
 * Options: --sheet=1, --cleanup=1, --output=<path>. Never for production.
 * See docs/healthy-start-dashboards-test-scenario.md.
 */

if (!drupal_is_cli()) {
  // Prevent execution from browser.
  return;
}

if (getenv('PANTHEON_ENVIRONMENT') == 'live') {
  drush_print('This script must not run on a live environment.');
  return;
}

if (!hedley_reports_dashboard_data_enabled()) {
  drush_print('Healthy Start is not enabled on this site; nothing to generate.');
  return;
}

define('HS_SCENARIO_STATE', 'hedley_reports_dashboard_test_scenario');

$state = variable_get(HS_SCENARIO_STATE, []);

if (drush_get_option('cleanup', FALSE)) {
  hs_scenario_cleanup($state);
  return;
}

if (drush_get_option('sheet', FALSE)) {
  if (empty($state['anchor'])) {
    drush_print('No scenario is stored. Run the script without options first.');
    return;
  }
  hs_scenario_print_sheet($state['anchor'], $state['cohort']);
  return;
}

if (!empty($state['nids'])) {
  drush_print('A scenario exists already. Run with --cleanup=1 first.');
  return;
}

$anchor = date('Y-m-d');
// January 1st of the year 450 days back, so every case is in the cohort.
$cohort = date('Y', strtotime("$anchor -450 days")) . '-01-01';
$state = [
  'anchor' => $anchor,
  'cohort' => $cohort,
  'previous_cohort' => variable_get('hedley_admin_healthy_start_first_cohort_date', ''),
  'nids' => [],
];
variable_set('hedley_admin_healthy_start_first_cohort_date', $cohort);

$sites = hs_scenario_create_sites($state);
$participants = [];
foreach (hs_scenario_cases() as $case) {
  $participants[] = hs_scenario_create_case($case, $sites[$case['site']], $anchor, $state);
  variable_set(HS_SCENARIO_STATE, $state);
}

// Only the scenario's pregnancies keep a record.
db_delete('field_data_field_reports_data')->condition('bundle', 'individual_participant')->execute();
db_delete('field_revision_field_reports_data')->condition('bundle', 'individual_participant')->execute();
cache_clear_all('field:node:', 'cache_field', TRUE);
entity_get_controller('node')->resetCache();
foreach ($participants as $nid) {
  hedley_reports_generate_dashboard_data_for_pregnancy(node_load($nid));
}

drush_print(format_string('Generated @count pregnancies; first cohort date set to @date.', [
  '@count' => count($participants),
  '@date' => $cohort,
]));
hs_scenario_print_sheet($anchor, $cohort);

/**
 * The scenario's health centers: two in one catchment area, one in another.
 *
 * @return array
 *   Site key => health center name.
 */
function hs_scenario_sites() {
  return [
    'A' => ['name' => 'HS Test Site A', 'area' => 'HS Test Area 1'],
    'B' => ['name' => 'HS Test Site B', 'area' => 'HS Test Area 1'],
    'C' => ['name' => 'HS Test Site C', 'area' => 'HS Test Area 2'],
  ];
}

/**
 * The pregnancies. Days count back from the day the scenario is generated.
 *
 * `ga` is the gestational age in days that day. `risk` and `pe` are stated,
 * not derived.
 *
 * @return array
 *   The cases.
 */
function hs_scenario_cases() {
  $visit = function ($ago, array $extra = []) {
    return $extra + ['ago' => $ago, 'type' => 'nurse'];
  };
  $visits = function (array $days) use ($visit) {
    return array_map($visit, $days);
  };
  $case = function ($site, $name, $ga, array $visits) {
    return ['site' => $site, 'name' => $name, 'ga' => $ga, 'visits' => $visits];
  };
  $outcome = function ($ago, $value, $location) {
    return ['ago' => $ago, 'value' => $value, 'location' => $location];
  };
  $seen = function ($ago, $type) {
    return ['ago' => $ago, 'type' => $type];
  };
  $child = function ($born, $weighed, array $visits) {
    return ['born' => $born, 'weighed' => $weighed, 'visits' => $visits];
  };

  $cases = [
    // Booking boundary: 12 weeks 6 days is early, 13 weeks is not.
    $case('A', 'A01 booked 12w6d', 92, [$visit(2, ['calcium' => TRUE])]),
    $case('A', 'A02 booked 13w0d', 93, [$visit(2)]),
    $case('A', 'A03 booked today 8w4d', 60, [$visit(0, ['type' => 'chw-1'])]),
    // Ultrasound boundary: week 20 fell 9 days back.
    [
      'site' => 'A',
      'name' => 'A04 scan day before 20w',
      'ga' => 149,
      'visits' => [$visit(80), $visit(10, ['us' => 10])],
    ],
    [
      'site' => 'A',
      'name' => 'A05 scan on the 20w day',
      'ga' => 149,
      'visits' => [$visit(80), $visit(9, ['us' => 9])],
    ],
    $case('A', 'A06 first seen after 20w', 149, [$visit(5)]),
    // Only a nurse's visit by week 20 makes a pregnancy count for the scan.
    $case('A', 'A15 CHW only by 20w', 149, [$visit(60, ['type' => 'chw-1'])]),
    $case('A', 'A16 CHW by 20w, nurse after', 149, [
      $visit(60, ['type' => 'chw-1']),
      $visit(4),
    ]),
    [
      'site' => 'A',
      'name' => 'A07 pre-eclampsia risk, aspirin',
      'ga' => 200,
      'risk' => TRUE,
      'pe' => TRUE,
      'visits' => [
        $visit(100, ['dx' => ['moderate-risk-of-preeclampsia']]),
        $visit(20, ['aspirin' => TRUE, 'calcium' => TRUE, 'gwg' => 'inadequate']),
      ],
    ],
    [
      'site' => 'A',
      'name' => 'A08 pre-eclampsia risk, no aspirin',
      'ga' => 180,
      'risk' => TRUE,
      'pe' => TRUE,
      'visits' => [
        $visit(45, ['dx' => ['high-risk-of-preeclampsia-initial'], 'gwg' => 'adequate']),
        $visit(9, ['calcium' => TRUE, 'gwg' => 'adequate']),
      ],
    ],
    // Deliveries. A postpartum visit is not an antenatal visit.
    [
      'site' => 'A',
      'name' => 'A09 facility birth, 8 visits',
      'ga' => 278,
      'visits' => array_merge(
        $visits([240, 210, 180, 150, 120, 90, 60, 30]),
        [$visit(1, ['type' => 'nurse-postpartum'])]
      ),
      'outcome' => $outcome(3, 'live-at-term', 'facility'),
      'child' => $child(3, 3, [$seen(1, 'well-child')]),
    ],
    [
      'site' => 'A',
      'name' => 'A10 home birth, preterm, 7 visits',
      'ga' => 265,
      'visits' => $visits([200, 170, 140, 110, 80, 50, 25]),
      'outcome' => $outcome(20, 'live-pre-term', 'home'),
      'child' => $child(20, 18, []),
    ],
    [
      'site' => 'A',
      'name' => 'A11 stillbirth at term, facility',
      'ga' => 320,
      'visits' => $visits([150, 100, 60]),
      'outcome' => $outcome(45, 'still-at-term', 'facility'),
    ],
    [
      'site' => 'A',
      'name' => 'A12 abortion',
      'ga' => 150,
      'visits' => $visits([90]),
      'outcome' => $outcome(80, 'abortions', 'facility'),
    ],
    $case('A', 'A13 overdue, never concluded', 300, $visits([250, 60])),
    [
      'site' => 'A',
      'name' => 'A14 birth last year, 9 visits',
      'ga' => 650,
      'visits' => $visits([440, 434, 428, 422, 416, 410, 404, 398, 392]),
      'outcome' => $outcome(380, 'live-at-term', 'facility'),
      'child' => [
        'born' => 380,
        'weighed' => NULL,
        'visits' => [$seen(150, 'nutrition'), $seen(9, 'group-nutrition')],
      ],
    ],
    // Site C: few pregnancies, so its rates cross the Program thresholds.
    $case('C', 'C01 booked today 10w', 70, [$visit(0)]),
    $case('C', 'C02 booked late', 170, [$visit(20, ['gwg' => 'adequate'])]),
    [
      'site' => 'C',
      'name' => 'C03 preterm facility birth',
      'ga' => 250,
      'visits' => $visits([120, 60, 15]),
      'outcome' => $outcome(9, 'live-pre-term', 'facility'),
      'child' => $child(9, 9, [$seen(2, 'well-child')]),
    ],
    [
      'site' => 'C',
      'name' => 'C04 scanned early',
      'ga' => 160,
      'visits' => [$visit(100), $visit(40, ['us' => 40, 'gwg' => 'adequate'])],
    ],
  ];

  // Site B: one high-risk criterion each, and two controls.
  $risks = [
    'B01 prior caesarean' => ['csections' => 1],
    'B02 diabetes in history' => ['history' => ['diabetes']],
    'B03 underweight MUAC 20' => ['muac' => 20],
    'B04 severe anaemia' => ['dx' => ['severe-anemia']],
    'B05 malaria' => ['dx' => ['malaria']],
    'B06 diabetes diagnosed' => ['dx' => ['diabetes']],
    'B07 HIV positive person' => [],
    'B08 mother aged 17' => [],
    'B09 mother aged 41' => [],
    'B10 control aged 18' => [],
    'B11 control aged 40, MUAC 21' => ['muac' => 21],
  ];
  $ago = [0, 2, 9, 20, 45, 80, 150, 250, 2, 9, 20];
  $index = 0;
  foreach ($risks as $name => $extra) {
    $cases[] = [
      'site' => 'B',
      'name' => $name,
      // Each pregnancy is 100 days along at its only visit.
      'ga' => 100 + $ago[$index],
      'risk' => strpos($name, 'control') === FALSE,
      'hiv' => $name == 'B07 HIV positive person',
      // Days past the birthday, clear of the boundary.
      'age_days' => [
        'B08 mother aged 17' => 17 * 365 + 300,
        'B09 mother aged 41' => 41 * 365 + 40,
        'B10 control aged 18' => 18 * 365 + 40,
        'B11 control aged 40, MUAC 21' => 40 * 365 + 300,
      ][$name] ?? 30 * 365,
      'visits' => [$visit($ago[$index], $extra)],
    ];
    $index++;
  }

  return array_map(function ($case) {
    return $case + [
      'risk' => FALSE,
      'pe' => FALSE,
      'hiv' => FALSE,
      'age_days' => 30 * 365,
      'outcome' => NULL,
      'child' => NULL,
    ];
  }, $cases);
}

/**
 * Saves a node and records it for the cleanup.
 *
 * @param string $type
 *   The content type.
 * @param array $fields
 *   Field name => value; a `target_id` or `value` column is picked by name.
 * @param array $state
 *   The stored scenario; the node ID is added.
 * @param string|null $created
 *   A YYYY-MM-DD creation date, or NULL for now.
 *
 * @return object
 *   The saved node.
 */
function hs_scenario_save($type, array $fields, array &$state, $created = NULL) {
  $references = [
    'field_catchment_area',
    'field_health_center',
    'field_individual_participant',
    'field_newborn',
    'field_person',
    'field_prenatal_encounter',
    'field_shards',
  ];
  $node = new stdClass();
  $node->type = $type;
  $node->uid = 1;
  $node->status = NODE_PUBLISHED;
  $node->language = LANGUAGE_NONE;
  node_object_prepare($node);
  if ($created) {
    $node->created = strtotime($created);
  }
  foreach ($fields as $name => $values) {
    if ($name == 'title') {
      $node->title = $values;
      continue;
    }
    $column = in_array($name, $references) ? 'target_id' : 'value';
    foreach ((array) $values as $value) {
      $node->{$name}[LANGUAGE_NONE][] = [$column => $value];
    }
  }
  node_save($node);
  $state['nids'][] = $node->nid;

  return $node;
}

/**
 * Formats a date the way the date fields store it.
 *
 * @param string $anchor
 *   The day the scenario is generated.
 * @param int $ago
 *   Days before the anchor; negative for a later day.
 *
 * @return string
 *   A YYYY-MM-DD 00:00:00 value.
 */
function hs_scenario_date($anchor, $ago) {
  return date('Y-m-d', strtotime("$anchor " . (-$ago) . ' days')) . ' 00:00:00';
}

/**
 * Creates the catchment areas and health centers.
 *
 * @param array $state
 *   The stored scenario.
 *
 * @return array
 *   Site key => health center node ID.
 */
function hs_scenario_create_sites(array &$state) {
  $areas = [];
  $sites = [];
  foreach (hs_scenario_sites() as $key => $site) {
    if (!isset($areas[$site['area']])) {
      $areas[$site['area']] = hs_scenario_save('catchment_area', ['title' => $site['area']], $state)->nid;
    }
    $sites[$key] = hs_scenario_save('health_center', [
      'title' => $site['name'],
      'field_catchment_area' => $areas[$site['area']],
    ], $state)->nid;
  }

  return $sites;
}

/**
 * Creates one pregnancy with its visits, outcome and newborn.
 *
 * @param array $case
 *   The case, as hs_scenario_cases() describes it.
 * @param int $site
 *   The health center node ID.
 * @param string $anchor
 *   The day the scenario is generated.
 * @param array $state
 *   The stored scenario.
 *
 * @return int
 *   The pregnancy's node ID.
 */
function hs_scenario_create_case(array $case, $site, $anchor, array &$state) {
  $date = function ($ago) use ($anchor) {
    return hs_scenario_date($anchor, $ago);
  };
  $first_visit = max(array_column($case['visits'], 'ago'));

  $mother = hs_scenario_save('person', [
    'field_first_name' => $case['name'],
    'field_second_name' => 'HSTEST',
    'field_gender' => 'female',
    'field_birth_date' => $date($first_visit + $case['age_days']),
    'field_hiv_status' => $case['hiv'] ? 'positive' : 'negative',
    'field_health_center' => $site,
    'field_shards' => $site,
  ], $state);

  $pregnancy_fields = [
    'field_person' => $mother->nid,
    'field_encounter_type' => 'antenatal',
    'field_expected_date_concluded' => $date($case['ga'] - 280),
    'field_shards' => $site,
  ];
  if ($case['outcome']) {
    $pregnancy_fields += [
      'field_date_concluded' => $date($case['outcome']['ago']),
      'field_outcome' => $case['outcome']['value'],
      'field_outcome_location' => $case['outcome']['location'],
    ];
  }
  if ($case['child']) {
    $pregnancy_fields['field_newborn'] = hs_scenario_create_child($case, $site, $anchor, $state);
  }
  $pregnancy = hs_scenario_save('individual_participant', $pregnancy_fields, $state, substr($date($first_visit), 0, 10));

  foreach ($case['visits'] as $visit) {
    $encounter_fields = [
      'field_individual_participant' => $pregnancy->nid,
      'field_scheduled_date' => $date($visit['ago']),
      'field_prenatal_encounter_type' => $visit['type'],
      'field_prenatal_diagnoses' => empty($visit['dx']) ? ['none'] : $visit['dx'],
      'field_shards' => $site,
    ];
    if (!empty($visit['gwg'])) {
      $encounter_fields['field_prenatal_indicators'] = $visit['gwg'] . '-gwg';
    }
    $encounter = hs_scenario_save('prenatal_encounter', $encounter_fields, $state);

    $measurement = function ($type, array $fields) use ($encounter, $mother, $site, $visit, $date, &$state) {
      hs_scenario_save($type, $fields + [
        'field_person' => $mother->nid,
        'field_prenatal_encounter' => $encounter->nid,
        'field_date_measured' => $date($visit['ago']),
        'field_shards' => $site,
      ], $state);
    };
    if (isset($visit['us'])) {
      $measurement('prenatal_ultrasound', ['field_execution_date' => $date($visit['us'])]);
    }
    foreach (['aspirin', 'calcium'] as $medication) {
      if (!empty($visit[$medication])) {
        $measurement("prenatal_$medication", ['field_administration_note' => 'administered-today']);
      }
    }
    if (isset($visit['csections'])) {
      $measurement('obstetric_history_step2', ['field_c_sections' => $visit['csections']]);
    }
    if (isset($visit['history'])) {
      $measurement('medical_history', ['field_medical_history' => $visit['history']]);
    }
    if (isset($visit['muac'])) {
      $measurement('prenatal_nutrition', [
        'field_muac' => $visit['muac'],
        'field_height' => 160,
        'field_weight' => 60,
      ]);
    }
  }

  return $pregnancy->nid;
}

/**
 * Creates a case's newborn with its birth weight and routine care visits.
 *
 * @param array $case
 *   The case; its `child` is set.
 * @param int $site
 *   The health center node ID.
 * @param string $anchor
 *   The day the scenario is generated.
 * @param array $state
 *   The stored scenario.
 *
 * @return int
 *   The child's person node ID.
 */
function hs_scenario_create_child(array $case, $site, $anchor, array &$state) {
  $child = hs_scenario_save('person', [
    'field_first_name' => $case['name'] . ' newborn',
    'field_second_name' => 'HSTEST',
    'field_gender' => 'female',
    'field_birth_date' => hs_scenario_date($anchor, $case['child']['born']),
    'field_health_center' => $site,
    'field_shards' => $site,
  ], $state);

  if ($case['child']['weighed'] !== NULL) {
    hs_scenario_save('well_child_pregnancy_summary', [
      'field_person' => $child->nid,
      'field_weight' => 3100,
      'field_date_measured' => hs_scenario_date($anchor, $case['child']['weighed']),
      'field_shards' => $site,
    ], $state);
  }

  foreach ($case['child']['visits'] as $visit) {
    $day = hs_scenario_date($anchor, $visit['ago']);
    if ($visit['type'] == 'group-nutrition') {
      hs_scenario_save('attendance', [
        'field_person' => $child->nid,
        'field_attended' => 1,
        'field_date_measured' => $day,
        'field_shards' => $site,
      ], $state);
      continue;
    }
    $participant = hs_scenario_save('individual_participant', [
      'field_person' => $child->nid,
      'field_encounter_type' => $visit['type'],
      'field_shards' => $site,
    ], $state);
    hs_scenario_save(str_replace('-', '_', $visit['type']) . '_encounter', [
      'field_individual_participant' => $participant->nid,
      'field_scheduled_date' => $day,
      'field_shards' => $site,
    ], $state);
  }

  return $child->nid;
}

/**
 * Deletes the scenario and restores the first cohort date.
 *
 * @param array $state
 *   The stored scenario.
 */
function hs_scenario_cleanup(array $state) {
  if (empty($state)) {
    drush_print('No scenario is stored.');
    return;
  }
  // Deleting content is refused outside super user mode; set for this run only.
  $GLOBALS['conf']['hedley_super_user_mode'] = TRUE;
  foreach (array_chunk($state['nids'], 50) as $nids) {
    node_delete_multiple($nids);
  }
  variable_set('hedley_admin_healthy_start_first_cohort_date', $state['previous_cohort']);
  variable_del(HS_SCENARIO_STATE);
  drush_print(format_string('Deleted @count nodes; first cohort date restored to "@date".', [
    '@count' => count($state['nids']),
    '@date' => $state['previous_cohort'],
  ]));
  drush_print('The other pregnancies have no dashboard record now: run dashboard-generate-pregnancy-data.php.');
}

/**
 * Turns the cases into dated facts, counted apart from the dashboards' code.
 *
 * @param string $anchor
 *   The day the scenario was generated.
 *
 * @return array
 *   One entry per case.
 */
function hs_scenario_facts($anchor) {
  $day = function ($ago) use ($anchor) {
    return substr(hs_scenario_date($anchor, $ago), 0, 10);
  };

  return array_map(function ($case) use ($day) {
    $antenatal = [];
    $nurse = [];
    $received = [];
    $scans = [];
    foreach ($case['visits'] as $visit) {
      if (strpos($visit['type'], 'postpartum') !== FALSE) {
        continue;
      }
      $antenatal[] = $day($visit['ago']);
      if ($visit['type'] == 'nurse') {
        $nurse[] = $day($visit['ago']);
      }
      foreach (['aspirin', 'calcium'] as $medication) {
        $received[$medication] = !empty($received[$medication]) || !empty($visit[$medication]);
      }
      if (!empty($visit['gwg'])) {
        $received['gwg'][] = $visit['gwg'];
      }
      if (isset($visit['us'])) {
        $scans[] = $day($visit['us']);
      }
    }
    sort($antenatal);

    return [
      'name' => $case['name'],
      'site' => $case['site'],
      'lmp' => $day($case['ga']),
      'week20' => $day($case['ga'] - 140),
      'antenatal' => $antenatal,
      'nurse' => $nurse,
      'scans' => $scans,
      'risk' => $case['risk'],
      'pe' => $case['pe'],
      'aspirin' => !empty($received['aspirin']),
      'calcium' => !empty($received['calcium']),
      'gwg' => isset($received['gwg']) ? $received['gwg'] : [],
      'concluded' => $case['outcome'] ? $day($case['outcome']['ago']) : NULL,
      'outcome' => $case['outcome'] ? $case['outcome']['value'] : NULL,
      'location' => $case['outcome'] ? $case['outcome']['location'] : NULL,
      'child' => $case['child'] ? [
        'born' => $day($case['child']['born']),
        'weighed' => $case['child']['weighed'] === NULL ? NULL : $day($case['child']['weighed']),
        'visits' => array_map(function ($visit) use ($day) {
          return $day($visit['ago']);
        }, $case['child']['visits']),
      ] : NULL,
    ];
  }, hs_scenario_cases());
}

/**
 * Whole days from one date to another.
 *
 * @param string $from
 *   A YYYY-MM-DD date.
 * @param string $to
 *   A YYYY-MM-DD date.
 *
 * @return int
 *   The days between them; negative when $to is earlier.
 */
function hs_scenario_days($from, $to) {
  return (int) round((strtotime("$to 12:00") - strtotime("$from 12:00")) / 86400);
}

/**
 * The Time filter's spans holding today, and the ones before them.
 *
 * @param string $today
 *   Today, YYYY-MM-DD.
 * @param string $cohort
 *   The first cohort date.
 *
 * @return array
 *   Period name => ['current' => [start, end], 'previous' => [start, end]].
 */
function hs_scenario_spans($today, $cohort) {
  $shift = function ($date, $change) {
    return date('Y-m-d', strtotime("$date $change"));
  };
  $month = date('Y-m-01', strtotime($today));
  $quarter_month = 3 * (int) ((date('n', strtotime($today)) - 1) / 3) + 1;
  $week = $shift($today, '-' . (hs_scenario_days($cohort, $today) % 7) . ' days');
  $quarter = date('Y-', strtotime($today)) . sprintf('%02d', $quarter_month) . '-01';
  $starts = [
    'Week' => [$week, '-7 days'],
    'Month' => [$month, '-1 month'],
    'Quarter' => [$quarter, '-3 months'],
    'Year' => [date('Y-01-01', strtotime($today)), '-1 year'],
  ];

  $spans = [];
  foreach ($starts as $period => $start) {
    $spans[$period] = [
      'current' => [$start[0], $today],
      'previous' => [$shift($start[0], $start[1]), $shift($start[0], '-1 day')],
    ];
  }

  return $spans;
}

/**
 * The figures of a group of pregnancies over a span.
 *
 * Each figure is [numerator, denominator], or a count. The rules are the
 * ones docs/healthy-start-dashboards.md states.
 *
 * @param array $facts
 *   Entries of hs_scenario_facts().
 * @param array $span
 *   Start and end dates, both included.
 * @param string $today
 *   Today, for the figures that ignore the span.
 *
 * @return array
 *   Figure name => value.
 */
function hs_scenario_figures(array $facts, array $span, $today) {
  $in = function ($date) use ($span) {
    return $date !== NULL && $date >= $span[0] && $date <= $span[1];
  };
  $any_in = function (array $dates) use ($in) {
    return (bool) array_filter($dates, $in);
  };
  $ratio = function (array $items, callable $is_met) {
    return [count(array_filter($items, $is_met)), count($items)];
  };
  $births = ['live-at-term', 'live-pre-term', 'still-at-term', 'still-pre-term'];

  $in_care = array_filter($facts, function ($fact) use ($today) {
    $ga = hs_scenario_days($fact['lmp'], $today);
    return !$fact['concluded'] && $ga >= 0 && $ga < 294;
  });
  $trimester = function ($from, $to) use ($in_care, $today) {
    return count(array_filter($in_care, function ($fact) use ($from, $to, $today) {
      $ga = hs_scenario_days($fact['lmp'], $today);
      return $ga >= $from && $ga < $to;
    }));
  };
  $booked = array_filter($facts, function ($fact) use ($in) {
    return $fact['antenatal'] && $in($fact['antenatal'][0]);
  });
  $seen = array_filter($facts, function ($fact) use ($any_in) {
    return $any_in($fact['antenatal']);
  });
  $concluded = array_filter($facts, function ($fact) use ($in) {
    return $in($fact['concluded']);
  });
  $born = array_filter($concluded, function ($fact) use ($births) {
    return in_array($fact['outcome'], $births);
  });
  $newborns = array_filter(array_column($facts, 'child'), function ($child) use ($in) {
    return $child && $in($child['born']);
  });

  $booking_days = array_values(array_map(function ($fact) {
    return hs_scenario_days($fact['lmp'], $fact['antenatal'][0]);
  }, $booked));
  sort($booking_days);
  $count = count($booking_days);
  $median = NULL;
  if ($count) {
    $middle = (int) ($count / 2);
    $median = $count % 2 ? $booking_days[$middle] : ($booking_days[$middle - 1] + $booking_days[$middle]) / 2;
    $median = (float) $median / 7;
  }

  return [
    'Women Currently in ANC Care' => count($in_care),
    'Pregnancies 1st Trimester' => $trimester(0, 91),
    'Pregnancies 2nd Trimester' => $trimester(91, 196),
    'Pregnancies 3rd Trimester' => $trimester(196, 294),
    'Total Deliveries (Institutional)' => count(array_filter($concluded, function ($fact) {
      return $fact['location'] == 'facility';
    })),
    'Total Deliveries (Program)' => count($born),
    'Total Children on Routine Care' => count(array_filter($facts, function ($fact) use ($any_in) {
      return $fact['child'] && $any_in($fact['child']['visits']);
    })),
    'Early ANC Booking Rate' => $ratio($booked, function ($fact) {
      return hs_scenario_days($fact['lmp'], $fact['antenatal'][0]) < 91;
    }),
    'Median GA at First ANC' => $median,
    'Early Ultrasound Coverage' => $ratio(array_filter($facts, function ($fact) use ($in) {
      return $in($fact['week20']) && $fact['nurse'] && min($fact['nurse']) <= $fact['week20'];
    }), function ($fact) {
      return $fact['scans'] && min($fact['scans']) < $fact['week20'];
    }),
    'High-Risk Pregnancy Rate' => $ratio($seen, function ($fact) {
      return $fact['risk'];
    }),
    'Complete ANC Attendance Rate' => $ratio($concluded, function ($fact) {
      return count($fact['antenatal']) >= 8;
    }),
    'Aspirin coverage' => $ratio(array_filter($seen, function ($fact) {
      return $fact['pe'];
    }), function ($fact) {
      return $fact['aspirin'];
    }),
    'Calcium coverage' => $ratio($seen, function ($fact) {
      return $fact['calcium'];
    }),
    'Inadequate GWG' => $ratio(array_filter($seen, function ($fact) {
      return $fact['gwg'];
    }), function ($fact) {
      return in_array('inadequate', $fact['gwg']);
    }),
    'Delayed or Missing Birth Weight' => $ratio($newborns, function ($child) {
      return $child['weighed'] === NULL || hs_scenario_days($child['born'], $child['weighed']) > 1;
    }),
    'Preterm Births' => $ratio($born, function ($fact) {
      return in_array($fact['outcome'], ['live-pre-term', 'still-pre-term']);
    }),
  ];
}

/**
 * Turns a [numerator, denominator] figure into a percentage.
 *
 * @param mixed $figure
 *   A [numerator, denominator] pair, or a plain value, returned as it is.
 *
 * @return float|null
 *   The rate, or NULL when nothing counts towards it.
 */
function hs_scenario_rate($figure) {
  if (!is_array($figure)) {
    return $figure;
  }

  return $figure[1] ? 100 * $figure[0] / $figure[1] : NULL;
}

/**
 * Formats a figure for the sheet: the value, and what it was counted from.
 *
 * @param mixed $figure
 *   A [numerator, denominator] pair, a count, a float or NULL.
 * @param string $unit
 *   The unit a float is shown with.
 *
 * @return string
 *   The cell's text; a dash when nothing counts towards the figure.
 */
function hs_scenario_cell($figure, $unit = '%') {
  if ($figure === NULL || (is_array($figure) && !$figure[1])) {
    return '—';
  }
  if (!is_array($figure)) {
    return is_float($figure) ? number_format($figure, 1) . " $unit" : (string) $figure;
  }

  return number_format(hs_scenario_rate($figure), 1) . "% ($figure[0]/$figure[1])";
}

/**
 * The Program blocks: the share of sites whose rate crosses a threshold.
 *
 * @param array $figures_by_site
 *   Site key => hs_scenario_figures() of that site.
 *
 * @return array
 *   Block name => [sites crossing, sites with a rate].
 */
function hs_scenario_program_blocks(array $figures_by_site) {
  // Block => figure, and the rate from which a site counts: at least, or over.
  $blocks = [
    'Early ANC Coverage ≥80%' => ['Early ANC Booking Rate', 'at least', 80],
    'Early Ultrasound Coverage ≥85%' => [
      'Early Ultrasound Coverage',
      'at least',
      85,
    ],
    'Sites with Inadequate GWG >10%' => ['Inadequate GWG', 'over', 10],
    'Sites with Delayed/Missing Birth Weight >5%' => [
      'Delayed or Missing Birth Weight',
      'over',
      5,
    ],
    'Sites with Elevated Preterm Births >15%' => ['Preterm Births', 'over', 15],
  ];

  $result = [];
  foreach ($blocks as $name => $block) {
    $rates = array_filter(array_map(function ($figures) use ($block) {
      return hs_scenario_rate($figures[$block[0]]);
    }, $figures_by_site), function ($rate) {
      return $rate !== NULL;
    });
    $crossing = array_filter($rates, function ($rate) use ($block) {
      return $block[1] == 'over' ? $rate > $block[2] : $rate >= $block[2];
    });
    $result[$name] = [count($crossing), count($rates)];
  }

  return $result;
}

/**
 * Prints what the dashboards must show today, as Markdown.
 *
 * @param string $anchor
 *   The day the scenario was generated.
 * @param string $cohort
 *   The first cohort date.
 */
function hs_scenario_print_sheet($anchor, $cohort) {
  $today = date('Y-m-d');
  $facts = hs_scenario_facts($anchor);
  $spans = hs_scenario_spans($today, $cohort);
  $sites = hs_scenario_sites();
  $by_site = [];
  foreach ($facts as $fact) {
    $by_site[$fact['site']][] = $fact;
  }

  $lines = [
    '# HealthyStart dashboards: expected figures',
    '',
    "Scenario generated $anchor, sheet for $today, first cohort date $cohort.",
    '',
    '| Period | From | To | Previous period |',
    '| --- | --- | --- | --- |',
  ];
  foreach ($spans as $period => $span) {
    $lines[] = "| $period | {$span['current'][0]} | {$span['current'][1]} | {$span['previous'][0]} to {$span['previous'][1]} |";
  }

  $table = function ($title, array $rows) use (&$lines, $spans) {
    $lines[] = '';
    $lines[] = "### $title";
    $lines[] = '';
    $lines[] = '| Figure | ' . implode(' | ', array_keys($spans)) . ' |';
    $lines[] = '| --- |' . str_repeat(' --- |', count($spans));
    foreach ($rows as $name => $cells) {
      $lines[] = "| $name | " . implode(' | ', $cells) . ' |';
    }
  };

  $tiles = [
    'Women Currently in ANC Care',
    'Pregnancies 1st Trimester',
    'Pregnancies 2nd Trimester',
    'Pregnancies 3rd Trimester',
    'Total Children on Routine Care',
  ];
  $blocks = [
    'Early ANC Booking Rate',
    'Median GA at First ANC',
    'Early Ultrasound Coverage',
    'High-Risk Pregnancy Rate',
    'Complete ANC Attendance Rate',
  ];
  $bars = ['Aspirin coverage', 'Calcium coverage'];

  // Facility dashboard, one section per site.
  foreach ($sites as $key => $site) {
    $lines[] = '';
    $lines[] = "## Facility dashboard: {$site['name']}";
    $rows = [];
    $averages = [];
    $changes = [];
    foreach ($spans as $period => $span) {
      $figures = hs_scenario_figures($by_site[$key], $span['current'], $today);
      $before = hs_scenario_figures($by_site[$key], $span['previous'], $today);
      foreach (array_merge($tiles, ['Total Deliveries (Institutional)']) as $name) {
        $rows[$name][] = hs_scenario_cell($figures[$name]);
      }
      foreach (array_merge($blocks, $bars) as $name) {
        $rows[$name][] = hs_scenario_cell($figures[$name], 'wk');
      }
      foreach ($blocks as $name) {
        $now = hs_scenario_rate($figures[$name]);
        $then = hs_scenario_rate($before[$name]);
        $changes[$name][] = ($now === NULL || $then === NULL) ? '—' : sprintf('%+.1f', $now - $then);

        // The mean of the other sites' values, over those that have one.
        $others = [];
        foreach (array_diff_key($by_site, [$key => TRUE]) as $other) {
          $value = hs_scenario_rate(hs_scenario_figures($other, $span['current'], $today)[$name]);
          if ($value !== NULL) {
            $others[] = $value;
          }
        }
        $averages[$name][] = $others ? number_format(array_sum($others) / count($others), 1) : '—';
      }
    }
    $table('Tiles, blocks and coverage bars', $rows);
    $table('Change from the previous period', $changes);
    $table('Inter-site average', $averages);

    // The trend chart and the drill down: one value per calendar month.
    $lines[] = '';
    $lines[] = '### Monthly values';
    $lines[] = '';
    $lines[] = '| Figure | Year | Jan | Feb | Mar | Apr | May | Jun | Jul | Aug | Sep | Oct | Nov | Dec |';
    $lines[] = '| --- |' . str_repeat(' --- |', 13);
    foreach ($blocks as $name) {
      for ($year = (int) substr($cohort, 0, 4); $year <= (int) substr($today, 0, 4); $year++) {
        $cells = [];
        for ($month = 1; $month <= 12; $month++) {
          $start = sprintf('%d-%02d-01', $year, $month);
          if ($start > $today) {
            $cells[] = '';
            continue;
          }
          $end = min($today, date('Y-m-t', strtotime($start)));
          $value = hs_scenario_rate(hs_scenario_figures($by_site[$key], [$start, $end], $today)[$name]);
          $cells[] = $value === NULL ? '—' : number_format($value, 1);
        }
        $lines[] = "| $name | $year | " . implode(' | ', $cells) . ' |';
      }
    }
  }

  // Program dashboard, per Location choice.
  $locations = ['All' => array_keys($sites)];
  foreach ($sites as $key => $site) {
    $locations[$site['area']][] = $key;
  }
  foreach ($locations as $location => $keys) {
    $lines[] = '';
    $lines[] = "## Program dashboard: Location $location";
    $selected = array_intersect_key($by_site, array_flip($keys));
    $all = $selected ? array_merge(...array_values($selected)) : [];
    $rows = [];
    foreach ($spans as $span) {
      $figures = hs_scenario_figures($all, $span['current'], $today);
      foreach (array_merge($tiles, ['Total Deliveries (Program)'], $bars) as $name) {
        $rows[$name][] = hs_scenario_cell($figures[$name]);
      }
      $figures_by_site = array_map(function ($site_facts) use ($span, $today) {
        return hs_scenario_figures($site_facts, $span['current'], $today);
      }, $selected);
      foreach (hs_scenario_program_blocks($figures_by_site) as $name => $block) {
        $rows[$name][] = hs_scenario_cell($block) . ' sites';
        if (in_array($name, ['Sites with Delayed/Missing Birth Weight >5%', 'Sites with Elevated Preterm Births >15%'])) {
          $rows["Alert: $name"][] = $block[0] ? "$block[0] sites" : 'none';
        }
      }
    }
    $table('Tiles, coverage bars, blocks and alerts', $rows);
  }

  $lines[] = '';
  $lines[] = '## The cases';
  $lines[] = '';
  $lines[] = '| Case | LMP | Antenatal visits | Scans | Concluded | Newborn |';
  $lines[] = '| --- | --- | --- | --- | --- | --- |';
  foreach ($facts as $fact) {
    $child = $fact['child']
      ? "born {$fact['child']['born']}, weighed " . ($fact['child']['weighed'] ?: 'never') . ', visits ' . (implode(', ', $fact['child']['visits']) ?: 'none')
      : '';
    $lines[] = "| {$fact['name']} | {$fact['lmp']} | " . implode(', ', $fact['antenatal']) . ' | ' . implode(', ', $fact['scans'])
      . ' | ' . ($fact['concluded'] ? "{$fact['concluded']} {$fact['outcome']}, {$fact['location']}" : '') . " | $child |";
  }

  $sheet = implode("\n", $lines) . "\n";
  drush_print($sheet);
  if ($output = drush_get_option('output', FALSE)) {
    file_put_contents($output, $sheet);
    drush_print("Sheet written to $output");
  }
}

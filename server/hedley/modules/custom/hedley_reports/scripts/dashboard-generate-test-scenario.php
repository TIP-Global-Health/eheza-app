<?php

/**
 * @file
 * Generates a known scenario for checking the HealthyStart dashboards.
 *
 * Execution: drush scr
 *   profiles/hedley/modules/custom/hedley_reports/scripts/dashboard-generate-test-scenario.php.
 *
 * Options: --sheet=1, --cleanup=1, --output=<path>, --format=json,
 * --today=<YYYY-MM-DD>. Never for production.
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

// The day to count from, like 2026-12-01; the server's today by default.
$today = drush_get_option('today', date('Y-m-d'));
if (!preg_match('/^\d{4}-\d{2}-\d{2}$/', $today) || date('Y-m-d', strtotime($today)) != $today) {
  drush_print("--today must be a date like 2026-12-01, not \"$today\".");
  return;
}

if (drush_get_option('cleanup', FALSE)) {
  hs_scenario_cleanup($state);
  return;
}

if (drush_get_option('sheet', FALSE)) {
  if (empty($state['anchor'])) {
    drush_print('No scenario is stored. Run the script without options first.');
    return;
  }
  hs_scenario_print_sheet($state['anchor'], $state['cohort'], $today);
  return;
}

if (!empty($state['nids'])) {
  drush_print('A scenario exists already. Run with --cleanup=1 first.');
  return;
}

$anchor = $today;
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
  $participants[hs_scenario_create_case($case, $sites[$case['site']], $anchor, $state)] = $case;
  variable_set(HS_SCENARIO_STATE, $state);
}

// Only the scenario's pregnancies keep a record.
db_delete('field_data_field_reports_data')->condition('bundle', 'individual_participant')->execute();
db_delete('field_revision_field_reports_data')->condition('bundle', 'individual_participant')->execute();
cache_clear_all('field:node:', 'cache_field', TRUE);
entity_get_controller('node')->resetCache();
foreach ($participants as $nid => $case) {
  $participant = node_load($nid);
  if (!$case['before_cohort']) {
    hedley_reports_generate_dashboard_data_for_pregnancy($participant);
    continue;
  }
  // A record written before the first cohort date was set: kept, not served.
  $participant->field_reports_data[LANGUAGE_NONE][0]['value'] = hedley_reports_dashboard_encode_record(hedley_reports_dashboard_pregnancy_record($participant));
  field_attach_update('node', $participant);
}

// With --format=json the standard output holds the JSON alone.
drush_print(format_string('Generated @count pregnancies; first cohort date set to @date.', [
  '@count' => count($participants),
  '@date' => $cohort,
]), 0, drush_get_option('format') == 'json' ? STDERR : NULL);
hs_scenario_print_sheet($anchor, $cohort, $today);

/**
 * The scenario's health centers: two in one catchment area, one in another.
 *
 * Site D, alone in a third area, has no pregnancy: no filter may list either.
 *
 * @return array
 *   Site key => health center name and catchment area name.
 */
function hs_scenario_sites() {
  return [
    'A' => ['name' => 'HS Test Site A', 'area' => 'HS Test Area 1'],
    'B' => ['name' => 'HS Test Site B', 'area' => 'HS Test Area 1'],
    'C' => ['name' => 'HS Test Site C', 'area' => 'HS Test Area 2'],
    'D' => ['name' => 'HS Test Site D (no pregnancies)', 'area' => 'HS Test Area 3'],
  ];
}

/**
 * The pregnancies, dated back from the day the scenario is generated.
 *
 * `ga` is days of gestation that day, NULL without an EDD. `risk`, `pe` and
 * `before_cohort` are stated, not derived.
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
  // A birth at 40 weeks, `born` days ago, seen once 120 days before it.
  $birth = function ($site, $name, $born, $weighed) use ($visit, $outcome, $child) {
    return [
      'site' => $site,
      'name' => $name,
      'ga' => 280 + $born,
      'visits' => [$visit($born + 120)],
      'outcome' => $outcome($born, 'live-at-term', 'facility'),
      'child' => $child($born, $weighed, []),
    ];
  };
  $calcium = ['calcium' => TRUE];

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
    // Calcium counts the women in ANC care today, wherever their visit fell.
    [
      'site' => 'A',
      'name' => 'A17 calcium, then birth',
      'ga' => 290,
      'visits' => [$visit(100, $calcium)],
      'outcome' => $outcome(10, 'live-at-term', 'facility'),
    ],
    $case('A', 'A18 calcium, 41w6d, not concluded', 293, [$visit(60, $calcium)]),
    $case('A', 'A19 calcium, 42w0d, not concluded', 294, [$visit(60, $calcium)]),
    // Without an EDD: out of the figures that need gestational age only.
    $case('A', 'A21 no EDD, seen 3 days ago', NULL, [$visit(3)]),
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
    // Births today: preterm fires site C's preterm alert, B12 at term not B's.
    [
      'site' => 'C',
      'name' => 'C05 preterm birth today',
      'ga' => 250,
      'visits' => $visits([100, 30]),
      'outcome' => $outcome(0, 'live-pre-term', 'facility'),
      'child' => $child(0, 0, []),
    ],
    // Birth weight is missing or delayed only over a day after birth. The
    // Facility alert counts the newborns of the last 7 days, today included.
    $birth('B', 'B12 born today, not weighed yet', 0, NULL),
    $birth('B', 'B13 born yesterday, not weighed yet', 1, NULL),
    $birth('B', 'B14 born 2 days ago, not weighed', 2, NULL),
    $birth('B', 'B15 born 6 days ago, weighed the next day', 6, 5),
    $birth('B', 'B16 born 6 days ago, weighed 2 days later', 6, 4),
    $birth('B', 'B17 born 7 days ago, not weighed', 7, NULL),
  ];

  // Site B: one high-risk criterion each, and two controls.
  $risks = [
    'B01 prior caesarean, older count' => ['csections' => 1],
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
    'B22 prior caesarean ticked in the past' => ['previous_delivery' => ['c-section-in-past']],
    'B23 prior caesarean ticked in previous delivery' => ['previous_delivery' => ['c-section-in-previous-delivery']],
    'B24 HIV in infectious disease history' => ['history' => ['none'], 'infectious' => ['hiv']],
  ];
  $ago = [0, 2, 9, 20, 45, 80, 150, 250, 2, 9, 20, 5, 15, 30];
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

  // Age on the exact days: one visit, `ago` days back, `shift` days from the
  // birthday. Under 18 means 17 completed years; over 40 means 41.
  $aged = function ($name, $years, $shift, $risk, $ago) use ($visit) {
    return [
      'site' => 'B',
      'name' => $name,
      'ga' => 100 + $ago,
      'risk' => $risk,
      'birthday' => [$years, $shift],
      'visits' => [$visit($ago)],
    ];
  };
  $cases[] = $aged('B18 first visit a day before 18th birthday', 18, -1, TRUE, 3);
  $cases[] = $aged('B19 first visit on 18th birthday', 18, 0, FALSE, 12);
  $cases[] = $aged('B20 first visit on 41st birthday', 41, 0, TRUE, 40);
  $cases[] = $aged('B21 first visit a day before 41st birthday', 41, -1, FALSE, 100);

  // Registered before the first cohort date and holding a record, as when
  // the date was set after the record was written. No dashboard shows it.
  $cases[] = [
    'site' => 'A',
    'name' => 'A20 registered before the cohort date',
    'ga' => 100,
    'before_cohort' => TRUE,
    'visits' => [$visit(5)],
  ];

  return array_map(function ($case) {
    return $case + [
      'risk' => FALSE,
      'pe' => FALSE,
      'hiv' => FALSE,
      'age_days' => 30 * 365,
      'birthday' => NULL,
      'before_cohort' => FALSE,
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
 * A birth date by the calendar, so leap days count.
 *
 * Seen 2026-06-14, 18 years and -1 give 2008-06-15: the day before the 18th
 * birthday. 29 February becomes the 28th.
 *
 * @param string $visit
 *   The first visit, YYYY-MM-DD 00:00:00.
 * @param int $years
 *   The birthday the visit falls near.
 * @param int $shift
 *   Days from that birthday to the visit: -1 for the day before.
 *
 * @return string
 *   A YYYY-MM-DD 00:00:00 value.
 */
function hs_scenario_birth_date($visit, $years, $shift) {
  list($year, $month, $day) = array_map('intval', explode('-', substr($visit, 0, 10)));
  $year -= $years;
  if (!checkdate($month, $day, $year)) {
    $day = 28;
  }

  return date('Y-m-d', strtotime(sprintf('%04d-%02d-%02d', $year, $month, $day) . ' ' . (-$shift) . ' days')) . ' 00:00:00';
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
  $birth_date = $case['birthday']
    ? hs_scenario_birth_date($date($first_visit), $case['birthday'][0], $case['birthday'][1])
    : $date($first_visit + $case['age_days']);
  // Over two years back: before the first cohort date, which is at most
  // 815 days back.
  $registered = $case['before_cohort'] ? 900 : $first_visit;

  $mother = hs_scenario_save('person', [
    'field_first_name' => $case['name'],
    'field_second_name' => 'HSTEST',
    'field_gender' => 'female',
    'field_birth_date' => $birth_date,
    'field_hiv_status' => $case['hiv'] ? 'positive' : 'negative',
    'field_health_center' => $site,
    'field_shards' => $site,
  ], $state);

  $pregnancy_fields = [
    'field_person' => $mother->nid,
    'field_encounter_type' => 'antenatal',
    'field_expected_date_concluded' => $case['ga'] === NULL ? [] : $date($case['ga'] - 280),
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
  $pregnancy = hs_scenario_save('individual_participant', $pregnancy_fields, $state, substr($date($registered), 0, 10));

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
    // The tablet ticks a previous C-section and sends -1 for the count it no
    // longer asks; older entries hold the count alone.
    if (isset($visit['csections']) || isset($visit['previous_delivery'])) {
      $measurement('obstetric_history_step2', [
        'field_c_sections' => $visit['csections'] ?? -1,
        'field_previous_delivery' => $visit['previous_delivery'] ?? [],
      ]);
    }
    if (isset($visit['history'])) {
      $measurement('medical_history', [
        'field_medical_history' => $visit['history'],
        'field_infectious_disease_history' => $visit['infectious'] ?? [],
      ]);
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
  // A pregnancy registered before the first cohort date is on no dashboard.
  $shown = array_filter(hs_scenario_cases(), function ($case) {
    return !$case['before_cohort'];
  });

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
      'lmp' => $case['ga'] === NULL ? NULL : $day($case['ga']),
      'week20' => $case['ga'] === NULL ? NULL : $day($case['ga'] - 140),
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
  }, array_values($shown));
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
 * Whether a newborn's birth weight is delayed or missing today.
 *
 * Delayed: weighed over a day after birth. Missing: not weighed over a day
 * after birth.
 *
 * @param array $child
 *   The `child` of an hs_scenario_facts() entry.
 * @param string $today
 *   Today, YYYY-MM-DD.
 *
 * @return bool
 *   TRUE when the birth weight is missing or delayed.
 */
function hs_scenario_weight_late(array $child, $today) {
  if ($child['weighed'] === NULL) {
    return hs_scenario_days($child['born'], $today) > 1;
  }

  return hs_scenario_days($child['born'], $child['weighed']) > 1;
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
  // The figures that need gestational age skip pregnancies without an LMP.
  $dated = array_filter($facts, function ($fact) {
    return $fact['lmp'] !== NULL;
  });

  $in_care = array_filter($dated, function ($fact) use ($today) {
    $ga = hs_scenario_days($fact['lmp'], $today);
    return !$fact['concluded'] && $ga >= 0 && $ga < 294;
  });
  $trimester = function ($from, $to) use ($in_care, $today) {
    return count(array_filter($in_care, function ($fact) use ($from, $to, $today) {
      $ga = hs_scenario_days($fact['lmp'], $today);
      return $ga >= $from && $ga < $to;
    }));
  };
  $booked = array_filter($dated, function ($fact) use ($in) {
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

  // Weeks at the first visit; the median of an even count is the mean of the
  // middle two.
  $booking_weeks = array_values(array_map(function ($fact) {
    return hs_scenario_days($fact['lmp'], $fact['antenatal'][0]) / 7;
  }, $booked));
  sort($booking_weeks);
  $count = count($booking_weeks);
  $median = NULL;
  if ($count) {
    $middle = (int) ($count / 2);
    $median = $count % 2 ? $booking_weeks[$middle] : ($booking_weeks[$middle - 1] + $booking_weeks[$middle]) / 2;
    $median = (float) $median;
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
    'Early Ultrasound Coverage' => $ratio(array_filter($dated, function ($fact) use ($in) {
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
    // The women in ANC care today, whatever the span.
    'Calcium coverage' => $ratio($in_care, function ($fact) {
      return $fact['calcium'];
    }),
    'Inadequate GWG' => $ratio(array_filter($seen, function ($fact) {
      return $fact['gwg'];
    }), function ($fact) {
      return in_array('inadequate', $fact['gwg']);
    }),
    'Delayed or Missing Birth Weight' => $ratio($newborns, function ($child) use ($today) {
      return hs_scenario_weight_late($child, $today);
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
 * The mean of the values that are set.
 *
 * @param array $values
 *   Numbers or NULL.
 *
 * @return float|null
 *   The mean, or NULL when no value is set.
 */
function hs_scenario_mean(array $values) {
  $values = array_filter($values, function ($value) {
    return $value !== NULL;
  });

  return $values ? array_sum($values) / count($values) : NULL;
}

/**
 * Rounds half up, on the shortest decimal form of the value.
 *
 * So 12.25 gives "12.3" with one decimal, and 62.5 gives "63" with none.
 *
 * @param float $value
 *   A value of 0 or more.
 * @param int $decimals
 *   The decimals to keep.
 *
 * @return string
 *   The rounded value.
 */
function hs_scenario_round($value, $decimals) {
  // The shortest form that reads back as the same float, like "12.25".
  $text = json_encode((float) $value);
  if (stripos($text, 'e') !== FALSE) {
    $text = sprintf('%.20F', $value);
  }
  list($whole, $fraction) = explode('.', $text . '.');
  $fraction = str_pad($fraction, $decimals + 1, '0');
  $number = (int) ($whole . substr($fraction, 0, $decimals)) + ($fraction[$decimals] >= '5' ? 1 : 0);
  $digits = str_pad((string) $number, $decimals + 1, '0', STR_PAD_LEFT);

  return $decimals ? substr($digits, 0, -$decimals) . '.' . substr($digits, -$decimals) : $digits;
}

/**
 * The text a dashboard shows for a value: whole percents, weeks to a decimal.
 *
 * @param float|null $value
 *   The value.
 * @param string $unit
 *   The unit: '%' or 'wk'.
 *
 * @return string
 *   Like "63%" or "13.1 wk"; a dash without a value.
 */
function hs_scenario_display($value, $unit) {
  if ($value === NULL) {
    return '—';
  }

  return $unit == 'wk' ? hs_scenario_round($value, 1) . ' wk' : hs_scenario_round($value, 0) . '%';
}

/**
 * A figure as the expectations hold it.
 *
 * @param mixed $figure
 *   A [numerator, denominator] pair, a count, weeks, a percentage or NULL.
 * @param string $unit
 *   The unit: 'count', '%' or 'wk'.
 *
 * @return array
 *   The value, the numerator and denominator of a pair, the unit, and the
 *   text the dashboard shows.
 */
function hs_scenario_entry($figure, $unit) {
  if ($unit == 'count') {
    return ['value' => $figure, 'unit' => $unit, 'display' => (string) $figure];
  }
  $value = hs_scenario_rate($figure);
  $entry = ['value' => $value === NULL ? NULL : (float) $value];
  if (is_array($figure)) {
    $entry += ['numerator' => $figure[0], 'denominator' => $figure[1]];
  }

  return $entry + [
    'unit' => $unit,
    'display' => hs_scenario_display($entry['value'], $unit),
  ];
}

/**
 * The change from the previous period, as a block shows it under its value.
 *
 * @param float|null $now
 *   The value over the period.
 * @param float|null $then
 *   The value over the previous period.
 * @param string $unit
 *   The unit: '%' or 'wk'.
 * @param string $period
 *   Week, Month, Quarter or Year.
 *
 * @return array|null
 *   The change, its direction (up, down or none) and its text, like
 *   "5% from prev. month". NULL when a value is missing: nothing shows.
 */
function hs_scenario_change($now, $then, $unit, $period) {
  if ($now === NULL || $then === NULL) {
    return NULL;
  }
  $change = $now - $then;
  $direction = 'none';
  if ($change > 0) {
    $direction = 'up';
  }
  elseif ($change < 0) {
    $direction = 'down';
  }

  return [
    'value' => $change,
    'direction' => $direction,
    'display' => hs_scenario_display(abs($change), $unit) . ' from prev. ' . strtolower($period),
  ];
}

/**
 * Text naming how many items an alert found, like "1 site" or "2 sites".
 *
 * @param int $count
 *   The items found.
 * @param string $one
 *   The item's name.
 * @param string $rest
 *   What follows the count.
 *
 * @return string
 *   The alert's text.
 */
function hs_scenario_alert_text($count, $one, $rest) {
  return $count . ' ' . $one . ($count == 1 ? '' : 's') . ' ' . $rest;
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
 * The Facility critical alerts of a site, which ignore the Time filter.
 *
 * @param array $facts
 *   The site's entries of hs_scenario_facts().
 * @param string $today
 *   Today, YYYY-MM-DD.
 *
 * @return array
 *   The alerts shown, and what each counted.
 */
function hs_scenario_facility_alerts(array $facts, $today) {
  $week = [date('Y-m-d', strtotime("$today -6 days")), $today];
  $newborns = array_filter(array_column($facts, 'child'), function ($child) use ($week) {
    return $child && $child['born'] >= $week[0] && $child['born'] <= $week[1];
  });
  $late = count(array_filter($newborns, function ($child) use ($today) {
    return hs_scenario_weight_late($child, $today);
  }));
  $month = [date('Y-m-01', strtotime($today)), $today];
  $preterm = hs_scenario_entry(hs_scenario_figures($facts, $month, $today)['Preterm Births'], '%');

  $shown = [];
  if ($late) {
    $shown[] = hs_scenario_alert_text($late, 'birth', 'missing birth weight in last 7 days');
  }
  if ($preterm['value'] !== NULL && $preterm['value'] > 15) {
    $shown[] = 'Preterm rate exceeded 15% this month';
  }

  return [
    'shown' => $shown,
    'birth_weight' => [
      'from' => $week[0],
      'to' => $week[1],
      'missing_or_delayed' => $late,
      'newborns' => count($newborns),
    ],
    'preterm' => ['from' => $month[0], 'to' => $month[1]] + $preterm,
  ];
}

/**
 * Block name => the id the dashboard gives its block, kpi-block-<id>.
 *
 * @return array
 *   The ids of both dashboards' blocks.
 */
function hs_scenario_block_ids() {
  return [
    'Early ANC Booking Rate' => 'anc-booking',
    'Median GA at First ANC' => 'median-ga',
    'Early Ultrasound Coverage' => 'ultrasound',
    'High-Risk Pregnancy Rate' => 'high-risk',
    'Complete ANC Attendance Rate' => 'complete-anc',
    'Early ANC Coverage ≥80%' => 'anc-cov80',
    'Early Ultrasound Coverage ≥85%' => 'ultrasound-p',
    'Sites with Inadequate GWG >10%' => 'inadequate-gwg',
    'Sites with Delayed/Missing Birth Weight >5%' => 'delayed-bw',
    'Sites with Elevated Preterm Births >15%' => 'preterm-sga',
  ];
}

/**
 * What both dashboards must show on a day.
 *
 * @param string $anchor
 *   The day the scenario was generated.
 * @param string $cohort
 *   The first cohort date.
 * @param string $today
 *   The day the dashboards are looked at.
 *
 * @return array
 *   Keyed so a test finds facility[site][period][figure],
 *   program[location][period][figure], and the alerts and monthly values.
 */
function hs_scenario_expectations($anchor, $cohort, $today) {
  $spans = hs_scenario_spans($today, $cohort);
  // Only the sites with a pregnancy in the cohort are intervention sites.
  $by_site = [];
  foreach (hs_scenario_facts($anchor) as $fact) {
    $by_site[$fact['site']][] = $fact;
  }
  $sites = array_intersect_key(hs_scenario_sites(), $by_site);
  $figures = function (array $facts, array $span) use ($today) {
    return hs_scenario_figures($facts, $span, $today);
  };
  $ids = hs_scenario_block_ids();
  $tiles = [
    'Women Currently in ANC Care',
    'Pregnancies 1st Trimester',
    'Pregnancies 2nd Trimester',
    'Pregnancies 3rd Trimester',
    'Total Children on Routine Care',
  ];
  $blocks = [
    'Early ANC Booking Rate' => '%',
    'Median GA at First ANC' => 'wk',
    'Early Ultrasound Coverage' => '%',
    'High-Risk Pregnancy Rate' => '%',
    'Complete ANC Attendance Rate' => '%',
  ];
  $bars = ['Aspirin coverage', 'Calcium coverage'];
  // The tiles, and the coverage bars, of a group of pregnancies.
  $summary = function (array $now, $deliveries) use ($tiles, $bars) {
    $view = [];
    foreach (array_merge($tiles, [$deliveries]) as $figure) {
      $view[$figure] = hs_scenario_entry($now[$figure], 'count');
    }
    foreach ($bars as $figure) {
      $view[$figure] = hs_scenario_entry($now[$figure], '%');
    }
    return $view;
  };

  $expected = [
    'anchor' => $anchor,
    'today' => $today,
    'cohort' => $cohort,
    'periods' => $spans,
    'sites' => [],
    'filters' => hs_scenario_filters($sites),
    'facility' => [],
    'facility_alerts' => [],
    'facility_monthly' => [],
    'program' => [],
    'program_alerts' => [],
  ];

  foreach ($sites as $key => $site) {
    $name = $site['name'];
    $expected['sites'][$name] = $site['area'];
    $others = array_diff_key($by_site, [$key => TRUE]);
    // The mean of the other sites' values, over those that have one.
    $average = function ($figure, array $span) use ($others, $figures) {
      return hs_scenario_mean(array_map(function ($facts) use ($figure, $span, $figures) {
        return hs_scenario_rate($figures($facts, $span)[$figure]);
      }, $others));
    };

    foreach ($spans as $period => $span) {
      $now = $figures($by_site[$key], $span['current']);
      $before = $figures($by_site[$key], $span['previous']);
      $view = $summary($now, 'Total Deliveries (Institutional)');
      foreach ($blocks as $figure => $unit) {
        $change = hs_scenario_change(hs_scenario_rate($now[$figure]), hs_scenario_rate($before[$figure]), $unit, $period);
        $view[$figure] = hs_scenario_entry($now[$figure], $unit) + [
          'id' => $ids[$figure],
          'change' => $change,
          'average' => hs_scenario_entry($average($figure, $span['current']), $unit),
        ];
      }
      $expected['facility'][$name][$period] = $view;
    }
    $expected['facility_alerts'][$name] = hs_scenario_facility_alerts($by_site[$key], $today);

    // The trend chart and the drill down: one value per calendar month.
    foreach ($blocks as $figure => $unit) {
      for ($year = (int) substr($cohort, 0, 4); $year <= (int) substr($today, 0, 4); $year++) {
        $months = [];
        for ($month = 1; $month <= 12; $month++) {
          $start = sprintf('%d-%02d-01', $year, $month);
          $span = [$start, min($today, date('Y-m-t', strtotime($start)))];
          $months[] = [
            'performance' => hs_scenario_entry($start > $today ? NULL : $figures($by_site[$key], $span)[$figure], $unit),
            'average' => hs_scenario_entry($start > $today ? NULL : $average($figure, $span), $unit),
          ];
        }
        $expected['facility_monthly'][$name][$figure][$year] = $months;
      }
    }
  }

  // Program dashboard, per Location choice.
  $locations = ['All' => array_keys($sites)];
  foreach ($sites as $key => $site) {
    $locations[$site['area']][] = $key;
  }
  foreach ($locations as $location => $keys) {
    $selected = array_intersect_key($by_site, array_flip($keys));
    $site_blocks = function (array $span) use ($selected, $figures) {
      return hs_scenario_program_blocks(array_map(function ($facts) use ($span, $figures) {
        return $figures($facts, $span);
      }, $selected));
    };
    foreach ($spans as $period => $span) {
      $view = $summary($figures(array_merge(...array_values($selected)), $span['current']), 'Total Deliveries (Program)');
      $now = $site_blocks($span['current']);
      $before = $site_blocks($span['previous']);
      foreach ($now as $figure => $block) {
        $view[$figure] = hs_scenario_entry($block, '%') + [
          'id' => $ids[$figure],
          'change' => hs_scenario_change(hs_scenario_rate($block), hs_scenario_rate($before[$figure]), '%', $period),
        ];
      }
      $expected['program'][$location][$period] = $view;

      $alerts = [
        'Sites with Delayed/Missing Birth Weight >5%' => 'with delayed birth weight recording',
        'Sites with Elevated Preterm Births >15%' => 'with preterm rate >15%',
      ];
      $shown = [];
      foreach ($alerts as $figure => $rest) {
        if ($now[$figure][0]) {
          $shown[] = hs_scenario_alert_text($now[$figure][0], 'site', $rest);
        }
      }
      $expected['program_alerts'][$location][$period] = $shown;
    }
  }

  return $expected;
}

/**
 * The options the site and Location filters list, by label.
 *
 * Names sort as the dashboards sort them, ignoring case.
 *
 * @param array $sites
 *   The intervention sites, as hs_scenario_sites() describes them.
 *
 * @return array
 *   The Facility site list and its default, the Program Location list, and
 *   the Program site list per Location.
 */
function hs_scenario_filters(array $sites) {
  $sorted = function (array $names) {
    $names = array_values(array_unique($names));
    usort($names, function ($a, $b) {
      return strcmp(strtolower($a), strtolower($b));
    });
    return $names;
  };
  $names = $sorted(array_column($sites, 'name'));
  $areas = $sorted(array_column($sites, 'area'));
  $program_site = ['All' => array_merge(['All'], $names)];
  foreach ($areas as $area) {
    $in_area = array_filter($sites, function ($site) use ($area) {
      return $site['area'] == $area;
    });
    $program_site[$area] = array_merge(['All'], $sorted(array_column($in_area, 'name')));
  }

  return [
    'facility_site' => $names,
    'facility_default' => $names[0],
    'program_location' => array_merge(['All'], $areas),
    'program_site' => $program_site,
  ];
}

/**
 * Formats a figure for the sheet: the value, and what it was counted from.
 *
 * @param array $entry
 *   An hs_scenario_entry().
 *
 * @return string
 *   The cell's text; a dash when nothing counts towards the figure.
 */
function hs_scenario_cell(array $entry) {
  if ($entry['value'] === NULL) {
    return '—';
  }
  if (isset($entry['numerator'])) {
    return number_format($entry['value'], 1) . "% ({$entry['numerator']}/{$entry['denominator']})";
  }
  if ($entry['unit'] == 'count') {
    return (string) $entry['value'];
  }

  return number_format($entry['value'], 1) . ($entry['unit'] == 'wk' ? ' wk' : '');
}

/**
 * The sheet as Markdown.
 *
 * @param array $expected
 *   An hs_scenario_expectations().
 * @param array $facts
 *   The entries of hs_scenario_facts(), for the list of cases.
 *
 * @return string
 *   The sheet.
 */
function hs_scenario_markdown(array $expected, array $facts) {
  $lines = [
    '# HealthyStart dashboards: expected figures',
    '',
    "Scenario generated {$expected['anchor']}, sheet for {$expected['today']}, first cohort date {$expected['cohort']}.",
    '',
    '| Period | From | To | Previous period |',
    '| --- | --- | --- | --- |',
  ];
  foreach ($expected['periods'] as $period => $span) {
    $lines[] = "| $period | {$span['current'][0]} | {$span['current'][1]} | {$span['previous'][0]} to {$span['previous'][1]} |";
  }

  $periods = array_keys($expected['periods']);
  $table = function ($title, array $rows) use (&$lines, $periods) {
    $lines[] = '';
    $lines[] = "### $title";
    $lines[] = '';
    $lines[] = '| Figure | ' . implode(' | ', $periods) . ' |';
    $lines[] = '| --- |' . str_repeat(' --- |', count($periods));
    foreach ($rows as $name => $cells) {
      $lines[] = "| $name | " . implode(' | ', $cells) . ' |';
    }
  };
  $change = function ($entry) {
    return $entry['change'] === NULL ? '—' : sprintf('%+.1f', $entry['change']['value']);
  };

  $filters = $expected['filters'];
  $lines[] = '';
  $lines[] = '## Filters';
  $lines[] = '';
  $lines[] = '| Filter | Options |';
  $lines[] = '| --- | --- |';
  $lines[] = '| Facility Intervention Site | ' . implode(', ', $filters['facility_site']) . " (selected: {$filters['facility_default']}) |";
  $lines[] = '| Program Location | ' . implode(', ', $filters['program_location']) . ' |';
  foreach ($filters['program_site'] as $location => $options) {
    $lines[] = "| Program Intervention Site, Location $location | " . implode(', ', $options) . ' |';
  }

  foreach ($expected['facility'] as $site => $views) {
    $lines[] = '';
    $lines[] = "## Facility dashboard: $site";
    $rows = [];
    $changes = [];
    $averages = [];
    foreach ($views as $view) {
      foreach ($view as $name => $entry) {
        $rows[$name][] = hs_scenario_cell($entry);
        if (isset($entry['id'])) {
          $changes[$name][] = $change($entry);
          $averages[$name][] = hs_scenario_cell($entry['average']);
        }
      }
    }
    $table('Tiles, blocks and coverage bars', $rows);
    $table('Change from the previous period', $changes);
    $table('Inter-site average', $averages);

    $alerts = $expected['facility_alerts'][$site];
    $weight = $alerts['birth_weight'];
    $preterm = $alerts['preterm'];
    $lines[] = '';
    $lines[] = '### Critical alerts, whatever the Time filter';
    $lines[] = '';
    $lines[] = '| Alert | Counted | Fires |';
    $lines[] = '| --- | --- | --- |';
    $lines[] = "| N births missing birth weight in last 7 days | {$weight['missing_or_delayed']} of {$weight['newborns']} newborns born {$weight['from']} to {$weight['to']} | "
      . ($weight['missing_or_delayed'] ? 'yes' : 'no') . ' |';
    $lines[] = '| Preterm rate exceeded 15% this month | ' . ($preterm['denominator'] ? hs_scenario_cell($preterm) . ' preterm, of' : 'No')
      . " births {$preterm['from']} to {$preterm['to']} | "
      . (in_array('Preterm rate exceeded 15% this month', $alerts['shown']) ? 'yes' : 'no') . ' |';
    $lines[] = '';
    $lines[] = 'The panel reads: ' . ($alerts['shown'] ? implode('; ', $alerts['shown']) : 'No active alerts.');

    $lines[] = '';
    $lines[] = '### Monthly values';
    $lines[] = '';
    $lines[] = '| Figure | Year | Jan | Feb | Mar | Apr | May | Jun | Jul | Aug | Sep | Oct | Nov | Dec |';
    $lines[] = '| --- |' . str_repeat(' --- |', 13);
    foreach ($expected['facility_monthly'][$site] as $name => $years) {
      foreach ($years as $year => $months) {
        $cells = [];
        foreach ($months as $index => $month) {
          $future = sprintf('%d-%02d-01', $year, $index + 1) > $expected['today'];
          $value = $month['performance']['value'];
          $cells[] = $future ? '' : ($value === NULL ? '—' : number_format($value, 1));
        }
        $lines[] = "| $name | $year | " . implode(' | ', $cells) . ' |';
      }
    }
  }

  foreach ($expected['program'] as $location => $views) {
    $lines[] = '';
    $lines[] = "## Program dashboard: Location $location";
    $rows = [];
    $changes = [];
    foreach ($views as $period => $view) {
      foreach ($view as $name => $entry) {
        $rows[$name][] = hs_scenario_cell($entry) . (isset($entry['id']) && $entry['value'] !== NULL ? ' sites' : '');
        if (isset($entry['id'])) {
          $changes[$name][] = $change($entry);
        }
      }
      $shown = $expected['program_alerts'][$location][$period];
      $rows['Alerts'][] = $shown ? implode('; ', $shown) : 'none';
    }
    $table('Tiles, coverage bars, blocks and alerts', $rows);
    $table('Change from the previous period', $changes);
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
    $lines[] = "| {$fact['name']} | " . ($fact['lmp'] ?: 'none') . ' | ' . implode(', ', $fact['antenatal']) . ' | ' . implode(', ', $fact['scans'])
      . ' | ' . ($fact['concluded'] ? "{$fact['concluded']} {$fact['outcome']}, {$fact['location']}" : '') . " | $child |";
  }

  return implode("\n", $lines) . "\n";
}

/**
 * Prints what the dashboards must show on a day, as Markdown or JSON.
 *
 * @param string $anchor
 *   The day the scenario was generated.
 * @param string $cohort
 *   The first cohort date.
 * @param string $today
 *   The day the dashboards are looked at.
 */
function hs_scenario_print_sheet($anchor, $cohort, $today) {
  $expected = hs_scenario_expectations($anchor, $cohort, $today);
  $json = drush_get_option('format', 'markdown') == 'json';
  $sheet = $json
    ? json_encode($expected, JSON_PRETTY_PRINT | JSON_UNESCAPED_UNICODE | JSON_UNESCAPED_SLASHES) . "\n"
    : hs_scenario_markdown($expected, hs_scenario_facts($anchor));
  drush_print($sheet);
  if ($output = drush_get_option('output', FALSE)) {
    file_put_contents($output, $sheet);
    // Kept off the standard output, so it holds the JSON alone.
    drush_print("Sheet written to $output", 0, $json ? STDERR : NULL);
  }
}

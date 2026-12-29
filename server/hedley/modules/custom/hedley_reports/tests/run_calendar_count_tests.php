<?php

/**
 * @file
 * Standalone tests of the months and years the Completion report counts.
 *
 * Runs without Drupal bootstrap: hedley_reports.module is loaded directly,
 * and nodes are held in memory.
 *
 * Months and years are counted by calendar date, as the app does: from
 * 1 January to 1 July is 6 months, whatever the timezone and its clock
 * changes. The timezone is set here to the one production runs in, since PHP
 * can count months differently in another one, such as UTC.
 */

define('LANGUAGE_NONE', 'und');
define('NODE_PUBLISHED', 1);
define('HEDLEY_GENERAL_LAB_EXPIRATION_PERIOD', 35);

date_default_timezone_set('Asia/Jerusalem');

require_once dirname(__DIR__) . '/hedley_reports.module';
require_once __DIR__ . '/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * The in-memory stand-in for an entity query, which matches by bundle only.
 *
 * Each case stores one family and one encounter, so the bundle is enough.
 */
class HedleyReportsFakeQuery {

  /**
   * The bundles to return.
   *
   * @var array
   */
  protected $bundles = [];

  /**
   * Keeps the bundles; the entity type is always node.
   */
  public function entityCondition($name, $value, $operator = NULL) {
    if ($name === 'bundle') {
      $this->bundles = (array) $value;
    }
    return $this;
  }

  /**
   * Accepts a property condition without applying it.
   */
  public function propertyCondition($name, $value, $operator = NULL) {
    return $this;
  }

  /**
   * Accepts a field condition without applying it.
   */
  public function fieldCondition($field, $column, $value, $operator = NULL) {
    return $this;
  }

  /**
   * Returns the stored nodes of the bundles, keyed as EntityFieldQuery does.
   */
  public function execute() {
    $found = array_filter(stored_nodes(), function ($node) {
      return in_array($node->type, $this->bundles, TRUE);
    });
    return $found ? ['node' => $found] : [];
  }

}

/**
 * Returns the stored nodes, after replacing them when new ones are given.
 */
function stored_nodes(array $replacement = NULL) {
  static $nodes = [];
  if ($replacement !== NULL) {
    $nodes = $replacement;
  }
  return $nodes;
}

/**
 * Stands in for the query factory of hedley_general.
 */
function hedley_general_create_entity_field_query_excluding_deleted() {
  return new HedleyReportsFakeQuery();
}

/**
 * Stands in for the loader of an individual encounter's measurements.
 */
function hedley_person_load_individual_encounter_measurements_ids($encounter_id, $encounter_type) {
  return array_keys(array_filter(stored_nodes(), function ($node) {
    return $node->type === 'nutrition_weight';
  }));
}

/**
 * Drupal node_load() stub.
 */
function node_load($nid) {
  return stored_nodes()[$nid] ?? FALSE;
}

/**
 * Drupal node_load_multiple() stub.
 */
function node_load_multiple(array $nids) {
  return array_intersect_key(stored_nodes(), array_flip($nids));
}

/**
 * Drupal variable_get() stub: the NCDA feature is on, at the Rwanda site.
 */
function variable_get($name, $default = NULL) {
  $variables = [
    'hedley_admin_feature_ncda_enabled' => TRUE,
    'hedley_general_site_name' => 'rwanda',
  ];
  return $variables[$name] ?? $default;
}

/**
 * Drupal watchdog() stub.
 */
function watchdog($type, $message) {
}

/**
 * Builds a node. Each field is given as [column, stored value].
 */
function build_node($type, array $fields = []) {
  $node = new stdClass();
  $node->type = $type;
  foreach ($fields as $name => [$column, $value]) {
    $node->{$name}[LANGUAGE_NONE][0][$column] = $value;
  }
  return $node;
}

/**
 * Returns the calendar day before a day, both as Y-m-d.
 */
function day_before($date) {
  return (new DateTime($date))->modify('-1 day')->format('Y-m-d');
}

/**
 * Returns the whole months between two days given as Y-m-d.
 */
function months_between($from, $to) {
  return hedley_reports_whole_months(new DateTime($from), new DateTime($to));
}

/**
 * Returns the whole years between two days given as Y-m-d.
 */
function years_between($from, $to) {
  return hedley_reports_whole_years(new DateTime($from), new DateTime($to));
}

/**
 * Tells whether a test last done on a day is expected again at a visit.
 */
function test_required($last_date, $visit_date, $period) {
  return hedley_reports_recurrent_test_required($last_date, new DateTime($visit_date), $period);
}

/**
 * Returns a person's age at an individual encounter, in months or days.
 */
function encounter_age($birth_date, $visit_date, $unit = 'month') {
  stored_nodes([
    1 => build_node('individual_participant', ['field_person' => ['target_id', 2]]),
    2 => build_node('person', ['field_birth_date' => ['value', "$birth_date 00:00:00"]]),
  ]);
  $encounter = build_node('nutrition_encounter', ['field_individual_participant' => ['target_id', 1]]);
  $encounter->nid = 3;
  return hedley_reports_resolve_age_for_individual_encounter($encounter, new DateTime($visit_date), $unit);
}

/**
 * Returns the codes a stored completion string expects.
 *
 * Example: 'a,b,e|a' gives ['a', 'b', 'e'].
 */
function expected_codes($completion) {
  return explode(',', explode('|', $completion)[0]);
}

/**
 * Tells whether a group visit expects MUAC and NCDA for a child.
 *
 * The child was weighed at an FBF group session, so the completion data has a
 * row for the child. NCDA is offered at FBF groups only.
 *
 * @return array
 *   Whether MUAC is expected, then whether NCDA is.
 */
function group_visit_expects($birth_date, $visit_date) {
  stored_nodes([
    1 => build_node('person', ['field_birth_date' => ['value', '1995-05-10 00:00:00']]),
    2 => build_node('person', ['field_birth_date' => ['value', "$birth_date 00:00:00"]]),
    3 => build_node('session', ['field_clinic' => ['target_id', 4]]),
    4 => build_node('clinic', ['field_group_type' => ['value', 'fbf']]),
    5 => build_node('pmtct_participant', [
      'field_person' => ['target_id', 2],
      'field_adult_activities' => ['value', 'mother'],
    ]),
    6 => build_node('weight', ['field_person' => ['target_id', 2]]),
  ]);
  $attendance = build_node('attendance', [
    'field_date_measured' => ['value', "$visit_date 00:00:00"],
    'field_person' => ['target_id', 1],
    'field_session' => ['target_id', 3],
  ]);
  $data = hedley_reports_generate_completion_data_for_nutrition_group_encounter($attendance);
  $codes = expected_codes($data['children']);
  return [in_array('e', $codes, TRUE), in_array('j', $codes, TRUE)];
}

/**
 * Tells whether a nurse's Nutrition visit expects MUAC and NCDA for a child.
 *
 * @return array
 *   Whether MUAC is expected, then whether NCDA is.
 */
function nutrition_visit_expects($birth_date, $visit_date) {
  stored_nodes([
    1 => build_node('individual_participant', ['field_person' => ['target_id', 2]]),
    2 => build_node('person', ['field_birth_date' => ['value', "$birth_date 00:00:00"]]),
    4 => build_node('nutrition_weight'),
  ]);
  $encounter = build_node('nutrition_encounter', [
    'field_individual_participant' => ['target_id', 1],
    'field_nutrition_encounter_type' => ['value', 'nurse'],
    'field_scheduled_date' => ['value', "$visit_date 00:00:00"],
  ]);
  $encounter->nid = 3;
  $data = hedley_reports_generate_completion_data_for_nutrition_individual_encounter($encounter);
  $codes = expected_codes($data['completion']);
  return [in_array('e', $codes, TRUE), in_array('j', $codes, TRUE)];
}

/**
 * Tells whether an Acute Illness visit expects MUAC and Nutrition.
 *
 * @return array
 *   Whether MUAC is expected, then whether Nutrition is.
 */
function acute_illness_visit_expects($birth_date, $visit_date, $is_initial = TRUE, $taken_by = 'nurse') {
  $expected = [];
  hedley_reports_acute_illness_add_physical_exam_activities([
    'age_in_months' => encounter_age($birth_date, $visit_date),
    'is_initial' => $is_initial,
    'start_date_obj' => new DateTime($visit_date),
    'taken_by' => $taken_by,
  ], $expected);
  return [
    in_array('acute_illness_muac', $expected, TRUE),
    in_array('acute_illness_nutrition', $expected, TRUE),
  ];
}

/**
 * Returns an earlier NCD visit where the given tests were done.
 *
 * @param array $tests
 *   For each test type, the day it was done, as Y-m-d. The results are in.
 */
function earlier_ncd_visit(array $tests) {
  $result_fields = [
    'ncd_creatinine_test' => 'field_creatinine_result',
    'ncd_hba1c_test' => 'field_hba1c_result',
    'ncd_hiv_test' => 'field_test_result',
    'ncd_lipid_panel_test' => 'field_total_cholesterol',
    'ncd_liver_function_test' => 'field_alt_result',
    'ncd_pregnancy_test' => 'field_test_result',
    'ncd_urine_dipstick_test' => 'field_protein',
  ];
  $measurements = array_fill_keys(array_keys($result_fields), NULL);
  foreach ($tests as $type => $date) {
    $result = $result_fields[$type] === 'field_test_result' ? 'negative' : '7';
    $measurements[$type] = build_node($type, [
      'field_date_measured' => ['value', "$date 00:00:00"],
      'field_execution_date' => ['value', "$date 00:00:00"],
      'field_test_execution_note' => ['value', 'run-today'],
      $result_fields[$type] => ['value', $result],
    ]);
  }
  return ['measurements_by_type' => $measurements];
}

/**
 * Returns the activities and lab tests an NCD visit expects.
 */
function ncd_visit_expected($birth_date, $visit_date, $gender = 'female', array $earlier_visits = []) {
  $encounter_data = [
    'previous_encounters_data' => $earlier_visits,
    'start_date_obj' => new DateTime($visit_date),
  ];
  $birth_date_obj = new DateTime($birth_date);
  $expected = hedley_reports_ncd_generate_expected_initial_activities($encounter_data, $birth_date_obj, $gender);
  hedley_reports_ncd_add_labs_activities($encounter_data, $birth_date_obj, $gender, $expected);
  return $expected;
}

/**
 * Tells whether an NCD visit expects Family Planning and the pregnancy test.
 *
 * @return array
 *   Whether Family Planning is expected, then whether the pregnancy test is.
 */
function fertile_age_activities($birth_date, $visit_date, $gender = 'female', array $earlier_visits = []) {
  $expected = ncd_visit_expected($birth_date, $visit_date, $gender, $earlier_visits);
  return [
    in_array('ncd_family_planning', $expected, TRUE),
    in_array('ncd_pregnancy_test', $expected, TRUE),
  ];
}

/**
 * Tells whether an NCD visit expects a test that was last done on a day.
 */
function ncd_test_expected_again($type, $last_date, $visit_date) {
  $expected = ncd_visit_expected('1980-06-15', $visit_date, 'male', [earlier_ncd_visit([$type => $last_date])]);
  return in_array($type, $expected, TRUE);
}

// Criterion: months and years are counted by calendar date, as the app does,
// whatever the clock changes in between. The pairs cross into summer time,
// into winter time, both, and neither.
$month_counts = [
  ['2025-01-01', '2025-06-30', 5],
  ['2025-01-01', '2025-07-01', 6],
  ['2025-01-01', '2025-07-02', 6],
  ['2024-07-01', '2024-12-31', 5],
  ['2024-07-01', '2025-01-01', 6],
  ['2025-03-01', '2025-04-01', 1],
  ['2025-10-01', '2025-11-01', 1],
  ['2025-01-01', '2025-01-01', 0],
  ['2025-01-01', '2025-01-31', 0],
  ['2025-01-01', '2025-02-01', 1],
  ['2025-06-01', '2025-07-01', 1],
  ['2025-01-15', '2025-07-14', 5],
  ['2025-01-15', '2025-07-15', 6],
  ['2025-07-31', '2026-01-30', 5],
  ['2025-07-31', '2026-01-31', 6],
  ['2023-03-01', '2024-02-29', 11],
  ['2024-03-01', '2025-03-01', 12],
];
foreach ($month_counts as [$from, $to, $months]) {
  assert_same(months_between($from, $to), $months, "Months are counted by calendar date: $from to $to is $months", $passed, $failed);
}

$year_counts = [
  ['2012-03-01', '2025-02-28', 12],
  ['2012-03-01', '2025-03-01', 13],
  ['2011-03-01', '2024-02-29', 12],
  ['2011-03-01', '2024-03-01', 13],
  ['1976-03-01', '2026-02-28', 49],
  ['1976-03-01', '2026-03-01', 50],
  ['1978-03-01', '2028-02-29', 49],
  ['1978-03-01', '2028-03-01', 50],
  ['2012-07-15', '2025-07-14', 12],
  ['2012-07-15', '2025-07-15', 13],
  ['2025-03-01', '2025-03-01', 0],
];
foreach ($year_counts as [$from, $to, $years]) {
  assert_same(years_between($from, $to), $years, "Years are counted by calendar date: $from to $to is $years", $passed, $failed);
}

// Every pair of days up to 13 months apart, starting on each day of two
// years. A month is reached on the same day of a later month or, when that
// month is too short to have it, on the 1st of the next one. Kigali and UTC
// have no clock changes; New York is behind UTC where Jerusalem is ahead.
foreach (['Asia/Jerusalem', 'Africa/Kigali', 'UTC', 'America/New_York'] as $timezone) {
  date_default_timezone_set($timezone);
  $wrong = 0;
  $examples = [];
  for ($start = 0; $start < 731; $start++) {
    $from = (new DateTime('2024-01-01'))->modify("+$start days");
    [$from_year, $from_month, $from_day] = array_map('intval', explode('-', $from->format('Y-n-j')));
    for ($days = 0; $days < 397; $days++) {
      $to = (clone $from)->modify("+$days days");
      [$to_year, $to_month, $to_day] = array_map('intval', explode('-', $to->format('Y-n-j')));
      $months = ($to_year - $from_year) * 12 + $to_month - $from_month - ($to_day < $from_day ? 1 : 0);
      $counted = hedley_reports_whole_months($from, $to);
      if ($counted !== $months) {
        $wrong++;
        if (count($examples) < 3) {
          $examples[] = $from->format('Y-m-d') . ' to ' . $to->format('Y-m-d') . ": $counted instead of $months";
        }
      }
    }
  }
  assert_same([$wrong, $examples], [0, []], "Months are counted by calendar date for every pair of days up to 13 months apart, in $timezone", $passed, $failed);
}
date_default_timezone_set('Asia/Jerusalem');

// Criterion: HbA1c last done on 2025-01-01, a visit on 2025-07-01 expects it
// again. The day before does not, and the day after does.
assert_same(test_required('2025-01-01', '2025-07-01', 6), TRUE, 'HbA1c last done on 2025-01-01: a visit on 2025-07-01 expects it again', $passed, $failed);
assert_same(ncd_test_expected_again('ncd_hba1c_test', '2025-01-01', '2025-07-01'), TRUE, 'HbA1c last done on 2025-01-01: an NCD visit on 2025-07-01 lists it as expected', $passed, $failed);
assert_same(test_required('2025-01-01', '2025-06-30', 6), FALSE, 'HbA1c last done on 2025-01-01: a visit on 2025-06-30 does not expect it', $passed, $failed);
assert_same(test_required('2025-01-01', '2025-07-02', 6), TRUE, 'HbA1c last done on 2025-01-01: a visit on 2025-07-02 expects it', $passed, $failed);

// Criterion: HbA1c last done on 2024-03-01, a visit on 2024-08-31 does not
// expect it, and one on 2024-09-01 does.
assert_same(test_required('2024-03-01', '2024-08-31', 6), FALSE, 'HbA1c last done on 2024-03-01: a visit on 2024-08-31 does not expect it', $passed, $failed);
assert_same(test_required('2024-03-01', '2024-09-01', 6), TRUE, 'HbA1c last done on 2024-03-01: a visit on 2024-09-01 expects it', $passed, $failed);
assert_same(ncd_test_expected_again('ncd_hba1c_test', '2024-03-01', '2024-08-31'), FALSE, 'HbA1c last done on 2024-03-01: an NCD visit on 2024-08-31 does not list it as expected', $passed, $failed);
assert_same(ncd_test_expected_again('ncd_hba1c_test', '2024-03-01', '2024-09-01'), TRUE, 'HbA1c last done on 2024-03-01: an NCD visit on 2024-09-01 lists it as expected', $passed, $failed);

// A test never done is always expected. FALSE is what an empty list of
// earlier test dates gives.
foreach ([NULL, FALSE, ''] as $never) {
  assert_same(test_required($never, '2025-07-01', 6), TRUE, 'A test with no last date (' . var_export($never, TRUE) . ') is expected', $passed, $failed);
}
assert_same(in_array('ncd_hba1c_test', ncd_visit_expected('1980-06-15', '2025-07-01'), TRUE), TRUE, 'HbA1c is expected at a first NCD visit', $passed, $failed);
assert_same(
  in_array('ncd_hba1c_test', ncd_visit_expected('1980-06-15', '2025-07-01', 'male', [
    earlier_ncd_visit(['ncd_hba1c_test' => '2024-01-01']),
    earlier_ncd_visit(['ncd_hba1c_test' => '2025-03-10']),
  ]), TRUE),
  FALSE,
  'HbA1c done at two earlier visits: the latest of them counts',
  $passed,
  $failed
);

// The tests with a period of 12 months, where the year ends in a leap
// February and where it starts after one.
foreach ([
  'ncd_creatinine_test',
  'ncd_lipid_panel_test',
  'ncd_liver_function_test',
  'ncd_urine_dipstick_test',
] as $type) {
  assert_same(
    [
      ncd_test_expected_again($type, '2023-03-01', '2024-02-29'),
      ncd_test_expected_again($type, '2023-03-01', '2024-03-01'),
      ncd_test_expected_again($type, '2024-03-01', '2025-02-28'),
      ncd_test_expected_again($type, '2024-03-01', '2025-03-01'),
    ],
    [FALSE, TRUE, FALSE, TRUE],
    "$type last done on 1 March is expected again on 1 March of the next year, and not the day before",
    $passed,
    $failed
  );
}

// Criterion: a child born on 2025-01-01, a group, Nutrition or Acute Illness
// visit on 2025-07-01 expects MUAC. NCDA, for children under 24 months, is
// expected at each of these nurse visits.
assert_same(group_visit_expects('2025-01-01', '2025-07-01'), [TRUE, TRUE], 'A child born on 2025-01-01: a group visit on 2025-07-01 expects MUAC', $passed, $failed);
assert_same(nutrition_visit_expects('2025-01-01', '2025-07-01'), [TRUE, TRUE], 'A child born on 2025-01-01: a Nutrition visit on 2025-07-01 expects MUAC', $passed, $failed);
assert_same(acute_illness_visit_expects('2025-01-01', '2025-07-01'), [TRUE, TRUE], 'A child born on 2025-01-01: an Acute Illness visit on 2025-07-01 expects MUAC', $passed, $failed);
assert_same(acute_illness_visit_expects('2025-01-01', '2025-07-01', FALSE, 'chw'), [TRUE, TRUE], 'A child born on 2025-01-01: a subsequent Acute Illness visit by a CHW on 2025-07-01 expects MUAC', $passed, $failed);
assert_same(encounter_age('2025-01-01', '2025-07-01'), 6, 'A child born on 2025-01-01 is 6 months old at an individual encounter on 2025-07-01', $passed, $failed);

// The day before 6 months MUAC is not expected, whichever way the clocks
// changed. From 1 March to 31 August the months must not run ahead.
foreach ([
  '2025-01-01' => '2025-07-01',
  '2024-03-01' => '2024-09-01',
  '2024-07-01' => '2025-01-01',
] as $birth_date => $six_months) {
  $visit_date = day_before($six_months);
  assert_same(
    [
      group_visit_expects($birth_date, $visit_date)[0],
      nutrition_visit_expects($birth_date, $visit_date)[0],
      acute_illness_visit_expects($birth_date, $visit_date)[0],
    ],
    [FALSE, FALSE, FALSE],
    "A child born on $birth_date: a group, Nutrition or Acute Illness visit on $visit_date does not expect MUAC",
    $passed,
    $failed
  );
}

// NCDA stops at 24 months, and Acute Illness MUAC and Nutrition at 5 years.
assert_same(group_visit_expects('2024-03-01', '2026-02-28'), [TRUE, TRUE], 'A child born on 2024-03-01, seen on 2026-02-28, is under 24 months: a group visit expects NCDA', $passed, $failed);
assert_same(nutrition_visit_expects('2024-03-01', '2026-02-28'), [TRUE, TRUE], 'A child born on 2024-03-01, seen on 2026-02-28, is under 24 months: a Nutrition visit expects NCDA', $passed, $failed);
assert_same(group_visit_expects('2024-03-01', '2026-03-01'), [TRUE, FALSE], 'A child born on 2024-03-01, seen on 2026-03-01, is 24 months old: a group visit does not expect NCDA', $passed, $failed);
assert_same(nutrition_visit_expects('2024-03-01', '2026-03-01'), [TRUE, FALSE], 'A child born on 2024-03-01, seen on 2026-03-01, is 24 months old: a Nutrition visit does not expect NCDA', $passed, $failed);
assert_same(acute_illness_visit_expects('2023-03-01', '2028-02-29'), [TRUE, TRUE], 'A child born on 2023-03-01, seen on 2028-02-29, is under 5 years: Acute Illness MUAC and Nutrition are expected', $passed, $failed);
assert_same(acute_illness_visit_expects('2024-03-01', '2029-03-01'), [FALSE, FALSE], 'A child born on 2024-03-01, seen on 2029-03-01, is 5 years old: Acute Illness MUAC and Nutrition are not expected', $passed, $failed);

// Criterion: NCD Family Planning and the pregnancy test are for women aged 13
// to 49.
assert_same(fertile_age_activities('2012-03-01', '2025-03-01'), [TRUE, TRUE], 'A woman born on 2012-03-01 is included on 2025-03-01: NCD Family Planning and the pregnancy test are expected', $passed, $failed);
assert_same(fertile_age_activities('1976-03-01', '2026-03-01'), [FALSE, FALSE], 'A woman born on 1976-03-01 is not included on 2026-03-01: NCD Family Planning and the pregnancy test are not expected', $passed, $failed);

// The last day of age 12 and of age 49, in common and in leap years.
assert_same(fertile_age_activities('2012-03-01', '2025-02-28'), [FALSE, FALSE], 'A woman born on 2012-03-01 is still 12 on 2025-02-28, and is not included', $passed, $failed);
assert_same(fertile_age_activities('2011-03-01', '2024-02-29'), [FALSE, FALSE], 'A woman born on 2011-03-01 is still 12 on 2024-02-29, and is not included', $passed, $failed);
assert_same(fertile_age_activities('1976-03-01', '2026-02-28'), [TRUE, TRUE], 'A woman born on 1976-03-01 is still 49 on 2026-02-28, and is included', $passed, $failed);
assert_same(fertile_age_activities('1978-03-01', '2028-02-29'), [TRUE, TRUE], 'A woman born on 1978-03-01 is still 49 on 2028-02-29, and is included', $passed, $failed);

// A man is never included. At a subsequent visit, a pregnancy test that was
// already done is not expected again, and Family Planning is.
assert_same(fertile_age_activities('2012-03-01', '2025-03-01', 'male'), [FALSE, FALSE], 'A man of 13 is not included', $passed, $failed);
assert_same(fertile_age_activities('2012-03-01', '2025-03-01', 'female', [earlier_ncd_visit([])]), [TRUE, TRUE], 'A woman of 13 with no pregnancy test at an earlier visit is included', $passed, $failed);
assert_same(fertile_age_activities('2012-03-01', '2025-03-01', 'female', [earlier_ncd_visit(['ncd_pregnancy_test' => '2025-02-01'])]), [TRUE, FALSE], 'A woman of 13 with a pregnancy test at an earlier visit is expected Family Planning only', $passed, $failed);

// Criterion: month ends do not change. For a last test on 2025-08-31, a visit
// on 2026-02-28 does not expect it, and one on 2026-03-01 does.
assert_same(test_required('2025-08-31', '2026-02-28', 6), FALSE, 'Month ends: for a last test on 2025-08-31, a visit on 2026-02-28 does not expect it', $passed, $failed);
assert_same(test_required('2025-08-31', '2026-03-01', 6), TRUE, 'Month ends: for a last test on 2025-08-31, a visit on 2026-03-01 expects it', $passed, $failed);
assert_same(ncd_test_expected_again('ncd_hba1c_test', '2025-08-31', '2026-02-28'), FALSE, 'Month ends: HbA1c last done on 2025-08-31 is not listed as expected at an NCD visit on 2026-02-28', $passed, $failed);
assert_same(ncd_test_expected_again('ncd_hba1c_test', '2025-08-31', '2026-03-01'), TRUE, 'Month ends: HbA1c last done on 2025-08-31 is listed as expected at an NCD visit on 2026-03-01', $passed, $failed);

// The other month-end shapes: a 30-day month, a leap February, and a start on
// 29 February.
$month_end_counts = [
  ['2025-03-31', '2025-09-30', 5],
  ['2025-03-31', '2025-10-01', 6],
  ['2023-08-31', '2024-02-29', 5],
  ['2023-08-31', '2024-03-01', 6],
  ['2024-02-29', '2025-02-28', 11],
  ['2024-02-29', '2025-03-01', 12],
  ['2025-02-28', '2025-08-28', 6],
];
foreach ($month_end_counts as [$from, $to, $months]) {
  assert_same(months_between($from, $to), $months, "Month ends: $from to $to is $months months", $passed, $failed);
}

// Criterion: counts in days and weeks do not change.
$day_counts = [
  ['2025-01-01', '2025-07-01', 181],
  ['2024-07-01', '2025-01-01', 184],
  ['2025-03-27', '2025-03-28', 1],
  ['2025-03-28', '2025-03-29', 1],
  ['2025-10-26', '2025-10-27', 1],
  ['2025-07-01', '2025-07-01', 0],
];
foreach ($day_counts as [$from, $to, $days]) {
  assert_same(encounter_age($from, $to, 'day'), $days, "Counts in days do not change: $from to $to is $days", $passed, $failed);
}
$week_counts = [
  ['2025-01-01', '2025-06-30', 25],
  ['2025-01-01', '2025-07-02', 26],
  ['2025-03-24', '2025-03-30', 0],
  ['2025-03-24', '2025-03-31', 1],
  ['2025-10-20', '2025-10-26', 0],
  ['2025-10-20', '2025-10-27', 1],
];
foreach ($week_counts as [$from, $to, $weeks]) {
  assert_same((int) hedley_reports_prenatal_calculate_ega_weeks(new DateTime($from), new DateTime($to)), $weeks, "Counts in weeks do not change: $from to $to is $weeks", $passed, $failed);
}
assert_same(encounter_age('2025-01-01', '2025-07-01', 'year'), NULL, 'An age in a unit that is not supported is NULL', $passed, $failed);

report_results('Calendar count', $passed, $failed);

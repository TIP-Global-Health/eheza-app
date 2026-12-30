<?php

/**
 * @file
 * Standalone tests of the lab tests the NCD Completion report expects.
 *
 * Runs without Drupal bootstrap: hedley_reports.module is loaded directly,
 * and measurements are built in memory. Values are strings, as Drupal loads
 * them: the normal protein result is '0'.
 */

define('LANGUAGE_NONE', 'und');
define('HEDLEY_GENERAL_LAB_EXPIRATION_PERIOD', 35);

date_default_timezone_set('Asia/Jerusalem');

require_once dirname(__DIR__) . '/hedley_reports.module';
require_once __DIR__ . '/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * Builds a lab test measurement.
 *
 * @param string $date
 *   The day the test was done, as Y-m-d.
 * @param array $results
 *   The result fields, as stored: field name to field value.
 * @param string $note
 *   The execution note.
 * @param string $date_measured
 *   The day of the visit that recorded the test, when it is another one.
 */
function build_lab_test($date, array $results = [], $note = 'run-today', $date_measured = NULL) {
  $test = new stdClass();
  $test->field_date_measured[LANGUAGE_NONE][0]['value'] = ($date_measured ?: $date) . ' 00:00:00';
  $test->field_execution_date[LANGUAGE_NONE][0]['value'] = "$date 00:00:00";
  $test->field_test_execution_note[LANGUAGE_NONE][0]['value'] = $note;
  foreach ($results as $field => $value) {
    $test->{$field} = $value;
  }
  return $test;
}

/**
 * Returns a field as Drupal stores it with a single value.
 */
function stored_value($value) {
  return [LANGUAGE_NONE => [['value' => $value]]];
}

/**
 * Builds a urine dipstick with a protein result.
 */
function build_dipstick($date, $protein, $note = 'run-today', $date_measured = NULL) {
  return build_lab_test($date, ['field_protein' => stored_value($protein)], $note, $date_measured);
}

/**
 * Returns an earlier NCD visit with the given lab tests, keyed by type.
 */
function earlier_visit(array $tests) {
  return [
    'measurements_by_type' => $tests + array_fill_keys([
      'ncd_creatinine_test',
      'ncd_hba1c_test',
      'ncd_hiv_test',
      'ncd_lipid_panel_test',
      'ncd_liver_function_test',
      'ncd_pregnancy_test',
      'ncd_urine_dipstick_test',
    ], NULL),
  ];
}

/**
 * Returns the lab tests a visit of a woman born in 1990 expects.
 *
 * @param string $visit_date
 *   The day of the visit, as Y-m-d.
 * @param array $earlier_visits
 *   The earlier visits, oldest first.
 */
function expected_labs($visit_date, array $earlier_visits) {
  $expected = [];
  hedley_reports_ncd_add_labs_activities([
    'previous_encounters_data' => $earlier_visits,
    'start_date_obj' => new DateTime($visit_date),
  ], new DateTime('1990-06-15'), 'female', $expected);
  return $expected;
}

/**
 * Tells whether a visit expects the urine dipstick.
 *
 * @param string $visit_date
 *   The day of the visit, as Y-m-d.
 * @param array $dipsticks
 *   The dipstick of each earlier visit, oldest first. NULL is a visit with no
 *   dipstick.
 */
function dipstick_expected($visit_date, array $dipsticks) {
  $earlier_visits = array_map(function ($dipstick) {
    return earlier_visit(['ncd_urine_dipstick_test' => $dipstick]);
  }, $dipsticks);
  return in_array('ncd_urine_dipstick_test', expected_labs($visit_date, $earlier_visits), TRUE);
}

/**
 * Returns the lab tests a visit expects, leaving out the urine dipstick.
 */
function other_expected_labs($visit_date, array $earlier_visits) {
  return array_values(array_diff(expected_labs($visit_date, $earlier_visits), ['ncd_urine_dipstick_test']));
}

// Criterion: after a urine dipstick with protein 0, the test is not expected
// at visits in the next 12 months, the same as after any other result. The
// test is done on 2025-05-01; 2025-06-06 is the 36th day after it.
foreach (['0', '+1', '+2', '+3', '+4'] as $protein) {
  $dipstick = build_dipstick('2025-05-01', $protein);
  foreach (['2025-06-05', '2025-06-06', '2025-07-01', '2026-04-30'] as $visit_date) {
    assert_same(dipstick_expected($visit_date, [$dipstick]), FALSE, "Urine dipstick with protein $protein on 2025-05-01: not expected on $visit_date", $passed, $failed);
  }
}

// Every note that says the test was run counts.
foreach ([
  'run-today',
  'run-previously',
  'run-confirmed-by-lab-tech',
] as $note) {
  $dipstick = build_dipstick('2025-05-01', '0', $note);
  assert_same(dipstick_expected('2025-07-01', [$dipstick]), FALSE, "Urine dipstick with protein 0 and the note $note: not expected 2 months later", $passed, $failed);
}

// A result stays known when later visits have no dipstick, one that was not
// performed, or one whose result was never entered.
assert_same(dipstick_expected('2025-09-01', [
  build_dipstick('2025-05-01', '0'),
  NULL,
]), FALSE, 'Protein 0, then a visit with no urine dipstick: not expected within 12 months', $passed, $failed);
assert_same(dipstick_expected('2025-09-01', [
  build_dipstick('2025-05-01', '0'),
  build_lab_test('2025-06-01', [], 'lack-of-reagents'),
]), FALSE, 'Protein 0, then a urine dipstick not performed: not expected within 12 months', $passed, $failed);
assert_same(dipstick_expected('2025-09-01', [
  build_dipstick('2025-05-01', '0'),
  build_lab_test('2025-06-01'),
]), FALSE, 'Protein 0, then a urine dipstick with no result: not expected within 12 months of the first', $passed, $failed);

// The latest result counts, whichever of the two is 0.
assert_same(dipstick_expected('2025-07-01', [
  build_dipstick('2024-03-01', '+2'),
  build_dipstick('2025-05-01', '0'),
]), FALSE, 'Protein +2 over 12 months ago, then protein 0 two months ago: not expected', $passed, $failed);
assert_same(dipstick_expected('2025-07-01', [
  build_dipstick('2024-03-01', '0'),
  build_dipstick('2025-05-01', '+2'),
]), FALSE, 'Protein 0 over 12 months ago, then protein +2 two months ago: not expected', $passed, $failed);

// Criterion: 12 months after the test, it is expected again.
foreach (['0', '+1', '+2', '+3', '+4'] as $protein) {
  $dipstick = build_dipstick('2025-05-01', $protein);
  foreach (['2026-05-01', '2026-05-02', '2027-05-01'] as $visit_date) {
    assert_same(dipstick_expected($visit_date, [$dipstick]), TRUE, "Urine dipstick with protein $protein on 2025-05-01: expected again on $visit_date", $passed, $failed);
  }
}

// A test run on 2025-02-01 and recorded at a visit on 2025-05-01: the 12
// months run from the day of the test.
$recorded_later = build_dipstick('2025-02-01', '0', 'run-previously', '2025-05-01');
assert_same(dipstick_expected('2026-01-31', [$recorded_later]), FALSE, 'Protein 0, recorded 3 months after the test: not expected the day before 12 months from the test', $passed, $failed);
assert_same(dipstick_expected('2026-02-01', [$recorded_later]), TRUE, 'Protein 0, recorded 3 months after the test: expected 12 months from the test', $passed, $failed);

// Criterion: a urine dipstick with no result entered is still expected again
// after 35 days, and not before. These are the ways a missing result can
// appear on a loaded node.
$no_result = [
  'no protein field' => [],
  'an empty protein field' => ['field_protein' => []],
  'a protein field with no items' => ['field_protein' => [LANGUAGE_NONE => []]],
  'a NULL protein value' => ['field_protein' => stored_value(NULL)],
  'an empty protein value' => ['field_protein' => stored_value('')],
];
foreach ($no_result as $shape => $results) {
  $dipstick = build_lab_test('2025-05-01', $results);
  foreach ([
    '2025-05-02' => FALSE,
    '2025-06-05' => FALSE,
    '2025-06-06' => TRUE,
    '2025-07-01' => TRUE,
  ] as $visit_date => $is_expected) {
    assert_same(dipstick_expected($visit_date, [$dipstick]), $is_expected, "Urine dipstick with no result ($shape) on 2025-05-01: " . ($is_expected ? 'expected again' : 'not expected') . " on $visit_date", $passed, $failed);
  }
}

// Criterion: when the earlier dipstick was not performed, the test is still
// expected. A protein value next to such a note does not make it performed.
foreach ([
  'lack-of-reagents',
  'lack-of-other-supplies',
  'no-equipment',
  'broken-equipment',
  'not-indicated',
  'not-present',
  'to-be-done-at-hospital',
] as $note) {
  $without_protein = build_lab_test('2025-05-01', [], $note);
  $with_protein = build_dipstick('2025-05-01', '0', $note);
  assert_same(dipstick_expected('2025-05-15', [$without_protein]), TRUE, "Urine dipstick not performed ($note): still expected", $passed, $failed);
  assert_same(dipstick_expected('2025-05-15', [$with_protein]), TRUE, "Urine dipstick not performed ($note), with protein 0 stored: still expected", $passed, $failed);
}
assert_same(dipstick_expected('2025-05-15', []), TRUE, 'First NCD visit: the urine dipstick is expected', $passed, $failed);
assert_same(dipstick_expected('2025-05-15', [NULL]), TRUE, 'No urine dipstick at the earlier visit: expected', $passed, $failed);

// Criterion: the other laboratory tests of the report do not change. The
// urine dipstick is left out of these lists.
$all_others = [
  'ncd_random_blood_sugar_test',
  'ncd_creatinine_test',
  'ncd_hba1c_test',
  'ncd_hiv_test',
  'ncd_lipid_panel_test',
  'ncd_liver_function_test',
  'ncd_pregnancy_test',
];
assert_same(other_expected_labs('2025-07-01', []), $all_others, 'Other lab tests: all are expected at a first visit', $passed, $failed);
foreach (['0', '+1'] as $protein) {
  $visit = earlier_visit(['ncd_urine_dipstick_test' => build_dipstick('2025-05-01', $protein)]);
  assert_same(other_expected_labs('2025-07-01', [$visit]), $all_others, "Other lab tests: all are expected when only a urine dipstick with protein $protein was done", $passed, $failed);
}

$others_with_results = earlier_visit([
  'ncd_creatinine_test' => build_lab_test('2025-05-01', ['field_creatinine_result' => stored_value('1.2')]),
  'ncd_hba1c_test' => build_lab_test('2025-05-01', ['field_hba1c_result' => stored_value('6.5')]),
  'ncd_hiv_test' => build_lab_test('2025-05-01', ['field_test_result' => stored_value('negative')]),
  'ncd_lipid_panel_test' => build_lab_test('2025-05-01', ['field_total_cholesterol' => stored_value('180')]),
  'ncd_liver_function_test' => build_lab_test('2025-05-01', ['field_alt_result' => stored_value('30')]),
  'ncd_pregnancy_test' => build_lab_test('2025-05-01', ['field_test_result' => stored_value('negative')]),
  'ncd_urine_dipstick_test' => build_dipstick('2025-05-01', '0'),
]);
foreach ([
  '2025-07-01' => ['ncd_random_blood_sugar_test'],
  '2025-10-31' => ['ncd_random_blood_sugar_test'],
  '2025-11-01' => ['ncd_random_blood_sugar_test', 'ncd_hba1c_test'],
  '2026-04-30' => ['ncd_random_blood_sugar_test', 'ncd_hba1c_test'],
  '2026-05-01' => [
    'ncd_random_blood_sugar_test',
    'ncd_creatinine_test',
    'ncd_hba1c_test',
    'ncd_lipid_panel_test',
    'ncd_liver_function_test',
  ],
] as $visit_date => $labs) {
  assert_same(other_expected_labs($visit_date, [$others_with_results]), $labs, "Other lab tests, all with results on 2025-05-01: expected on $visit_date", $passed, $failed);
}

// With no results entered, the tests sent to a laboratory are expected again
// after 35 days. The HIV and pregnancy tests are read on the spot, and count
// only with a result.
$others_without_results = earlier_visit(array_fill_keys(array_slice($all_others, 1), build_lab_test('2025-05-01')));
assert_same(other_expected_labs('2025-06-05', [$others_without_results]), [
  'ncd_random_blood_sugar_test',
  'ncd_hiv_test',
  'ncd_pregnancy_test',
], 'Other lab tests, with no results on 2025-05-01: expected on 2025-06-05', $passed, $failed);
assert_same(other_expected_labs('2025-06-06', [$others_without_results]), $all_others, 'Other lab tests, with no results on 2025-05-01: all are expected on 2025-06-06', $passed, $failed);

report_results('NCD completion', $passed, $failed);

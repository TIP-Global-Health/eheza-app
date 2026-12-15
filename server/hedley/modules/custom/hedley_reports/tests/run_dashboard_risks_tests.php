<?php

/**
 * @file
 * Standalone tests of the risks in the HealthyStart dashboard record.
 *
 * Runs without Drupal bootstrap: hedley_reports.dashboard.inc is loaded
 * directly, with the constants it reads defined here.
 *
 * The age risk is "under 18 or over 40", in completed years at the first
 * visit, or at registration when there is no visit. Over 40 means 41
 * completed years: the 41st birthday is at risk, the day before is not.
 */

define('LANGUAGE_NONE', 'und');
define('HEDLEY_ACTIVITY_PRENATAL_NUTRITION_CONTENT_TYPE', 'prenatal_nutrition');
define('HEDLEY_ACTIVITY_PRENATAL_OBSTETRIC_HISTORY_STEP2_CONTENT_TYPE', 'obstetric_history_step2');

require_once dirname(__DIR__) . '/hedley_reports.dashboard.inc';
require_once __DIR__ . '/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * Builds the part of a record the risks read.
 *
 * @param string|null $birth_date
 *   The mother's birth date, as Y-m-d.
 * @param string $created
 *   The registration date, as Y-m-d.
 * @param array $visit_dates
 *   Visit dates, earliest first.
 */
function risks_record($birth_date, $created, array $visit_dates = []) {
  return [
    'created' => $created,
    'mbd' => $birth_date,
    'visits' => array_map(function ($date) {
      return ['d' => $date];
    }, $visit_dates),
  ];
}

/**
 * Tells whether a record raises the age risk, with no other risk source.
 */
function age_risk(array $record) {
  return hedley_reports_dashboard_risks($record, [], no_risk_sources()) === ['age'];
}

/**
 * The measurement risk flags, none raised.
 */
function no_risk_sources() {
  return [
    'csection' => FALSE,
    'hiv' => FALSE,
    'ncd' => FALSE,
    'underweight' => FALSE,
  ];
}

// Under 18: born 2008-06-15, the 18th birthday is 2026-06-15.
assert_same(age_risk(risks_record('2008-06-15', '2026-01-01', ['2026-06-14'])), TRUE, 'First visit the day before her 18th birthday: 17, at risk', $passed, $failed);
assert_same(age_risk(risks_record('2008-06-15', '2026-01-01', ['2026-06-15'])), FALSE, 'First visit on her 18th birthday: 18, not at risk', $passed, $failed);
assert_same(age_risk(risks_record('2008-06-15', '2026-01-01', ['2026-06-16'])), FALSE, 'First visit the day after her 18th birthday: 18, not at risk', $passed, $failed);

// Over 40: born 1985-06-15, the 41st birthday is 2026-06-15.
assert_same(age_risk(risks_record('1985-06-15', '2026-01-01', ['2026-06-14'])), FALSE, 'First visit the day before her 41st birthday: 40, not at risk', $passed, $failed);
assert_same(age_risk(risks_record('1985-06-15', '2026-01-01', ['2026-06-15'])), TRUE, 'First visit on her 41st birthday: 41, at risk', $passed, $failed);
assert_same(age_risk(risks_record('1985-06-15', '2026-01-01', ['2026-06-16'])), TRUE, 'First visit the day after her 41st birthday: 41, at risk', $passed, $failed);

// Only the first visit counts; a later visit after the birthday does not.
assert_same(age_risk(risks_record('2008-06-15', '2026-01-01', ['2026-06-14', '2026-07-01'])), TRUE, 'Visits either side of her 18th birthday: the first, at 17, counts', $passed, $failed);

// Without a visit, the registration date counts.
assert_same(age_risk(risks_record('2008-06-15', '2026-06-14')), TRUE, 'No visit, registered the day before her 18th birthday: at risk', $passed, $failed);
assert_same(age_risk(risks_record('2008-06-15', '2026-06-15')), FALSE, 'No visit, registered on her 18th birthday: not at risk', $passed, $failed);

// The leap years between birth and visit do not move the birthday: 365.25
// days a year put a visit on the birthday itself a year short.
assert_same(age_risk(risks_record('2008-03-01', '2026-01-01', ['2026-02-28'])), TRUE, 'Born 2008-03-01, seen 2026-02-28: 17, at risk', $passed, $failed);
assert_same(age_risk(risks_record('2008-03-01', '2026-01-01', ['2026-03-01'])), FALSE, 'Born 2008-03-01, seen 2026-03-01: 18, not at risk', $passed, $failed);
assert_same(age_risk(risks_record('1985-03-01', '2026-01-01', ['2026-03-01'])), TRUE, 'Born 1985-03-01, seen 2026-03-01: 41, at risk', $passed, $failed);

// A visit on 29 February: born on 1 March, the birthday is still to come.
assert_same(age_risk(risks_record('2010-03-01', '2028-01-01', ['2028-02-29'])), TRUE, 'Born 2010-03-01, seen 2028-02-29: 17, at risk', $passed, $failed);
assert_same(age_risk(risks_record('1987-03-01', '2028-01-01', ['2028-02-29'])), FALSE, 'Born 1987-03-01, seen 2028-02-29: 40, not at risk', $passed, $failed);
assert_same(age_risk(risks_record('2010-02-28', '2028-01-01', ['2028-02-29'])), FALSE, 'Born 2010-02-28, seen 2028-02-29: 18, not at risk', $passed, $failed);

// Born on 29 February: outside leap years, a year older on 1 March.
assert_same(age_risk(risks_record('2008-02-29', '2026-01-01', ['2026-02-28'])), TRUE, 'Born 2008-02-29, seen 2026-02-28: 17, at risk', $passed, $failed);
assert_same(age_risk(risks_record('2008-02-29', '2026-01-01', ['2026-03-01'])), FALSE, 'Born 2008-02-29, seen 2026-03-01: 18, not at risk', $passed, $failed);

// Guards: an age well inside the range, and no birth date, raise nothing.
assert_same(age_risk(risks_record('2000-06-15', '2026-01-01', ['2026-06-14'])), FALSE, 'guard: 25 at the first visit, not at risk', $passed, $failed);
assert_same(age_risk(risks_record(NULL, '2026-01-01', ['2026-06-14'])), FALSE, 'guard: no birth date, not at risk', $passed, $failed);

// The completed years themselves.
assert_same(hedley_reports_dashboard_age_in_years('2008-06-15', '2026-06-14'), 17, 'Age the day before the 18th birthday is 17', $passed, $failed);
assert_same(hedley_reports_dashboard_age_in_years('2008-06-15', '2026-06-15'), 18, 'Age on the 18th birthday is 18', $passed, $failed);
assert_same(hedley_reports_dashboard_age_in_years('2026-06-15', '2026-06-14'), -1, 'A birth date one day after the date gives -1', $passed, $failed);

/**
 * Builds a measurement of a bundle, with list fields holding the values.
 *
 * @param string $type
 *   The bundle.
 * @param array $fields
 *   Field name => values, for example ['field_c_sections' => [2]].
 */
function risks_measurement($type, array $fields) {
  $measurement = new stdClass();
  $measurement->type = $type;
  foreach ($fields as $field_name => $values) {
    $measurement->{$field_name}[LANGUAGE_NONE] = array_map(function ($value) {
      return ['value' => $value];
    }, $values);
  }

  return $measurement;
}

/**
 * The risk sources a single measurement raises.
 */
function measurement_risks($measurement) {
  $ultrasounds = [];
  $sources = no_risk_sources();
  hedley_reports_dashboard_collect_measurement($measurement, $ultrasounds, $sources);

  return array_keys(array_filter($sources));
}

/**
 * Builds an obstetric history step 2 measurement.
 */
function obstetric_history(array $previous_delivery, $c_sections = -1) {
  return risks_measurement('obstetric_history_step2', [
    'field_previous_delivery' => $previous_delivery,
    'field_c_sections' => [$c_sections],
  ]);
}

/**
 * Builds a medical history measurement.
 */
function medical_history(array $history, array $infectious = []) {
  return risks_measurement('medical_history', [
    'field_medical_history' => $history,
    'field_infectious_disease_history' => $infectious,
  ]);
}

// A prior C-section, as the tablet records it in the obstetric history.
assert_same(measurement_risks(obstetric_history(['c-section-in-past'])), ['csection'], 'C-section in the past raises csection', $passed, $failed);
assert_same(measurement_risks(obstetric_history(['c-section-in-previous-delivery'])), ['csection'], 'C-section in the previous delivery raises csection', $passed, $failed);
assert_same(measurement_risks(obstetric_history(['c-section-in-past', 'c-section-in-previous-delivery'])), ['csection'], 'Both C-section values raise csection once', $passed, $failed);
assert_same(measurement_risks(obstetric_history(['none'], 2)), ['csection'], 'An older entry with a C-section count of 2 raises csection', $passed, $failed);
assert_same(measurement_risks(obstetric_history(['none'])), [], 'guard: no C-section and the count at -1 raise nothing', $passed, $failed);
assert_same(measurement_risks(obstetric_history([], 0)), [], 'guard: an older entry with a count of 0 raises nothing', $passed, $failed);

// HIV, as the tablet records it in the medical history.
assert_same(measurement_risks(medical_history(['none'], ['hiv'])), ['hiv'], 'HIV in the infectious disease history raises hiv', $passed, $failed);
assert_same(measurement_risks(medical_history(['hiv'])), ['hiv'], 'An older entry with HIV in the medical history raises hiv', $passed, $failed);
assert_same(measurement_risks(medical_history(['diabetes'], ['hiv', 'tuberculosis-past'])), ['hiv', 'ncd'], 'HIV and diabetes raise hiv and ncd', $passed, $failed);
assert_same(measurement_risks(medical_history(['none'], ['tuberculosis-present'])), [], 'guard: tuberculosis alone raises nothing', $passed, $failed);

// The flags reach the record's risks.
$flags = ['csection' => TRUE, 'hiv' => TRUE] + no_risk_sources();
assert_same(hedley_reports_dashboard_risks(risks_record(NULL, '2026-01-01'), [], $flags), ['csection', 'hiv'], 'The csection and hiv flags become risks', $passed, $failed);

report_results('Dashboard risks', $passed, $failed);

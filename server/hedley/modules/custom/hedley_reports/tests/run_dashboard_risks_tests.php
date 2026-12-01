<?php

/**
 * @file
 * Standalone tests of the age risk in the HealthyStart dashboard record.
 *
 * Runs without Drupal bootstrap: hedley_reports.dashboard.inc is loaded
 * directly, and hedley_reports_dashboard_risks() needs no Drupal function.
 *
 * The age risk is "under 18 or over 40", in completed years at the first
 * visit, or at registration when there is no visit. Over 40 means 41
 * completed years: the 41st birthday is at risk, the day before is not.
 */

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
  $sources = [
    'csection' => FALSE,
    'hiv' => FALSE,
    'ncd' => FALSE,
    'underweight' => FALSE,
  ];

  return hedley_reports_dashboard_risks($record, [], $sources) === ['age'];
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

report_results('Dashboard risks', $passed, $failed);

<?php

/**
 * @file
 * Standalone tests of the Prenatal completion rules.
 *
 * Runs without Drupal bootstrap: hedley_reports.module is loaded directly.
 */

define('LANGUAGE_NONE', 'und');

require_once dirname(__DIR__) . '/hedley_reports.module';
require_once __DIR__ . '/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * Builds a danger signs measurement with the given signs.
 */
function danger_signs(array $signs) {
  $measurement = new stdClass();
  $measurement->field_danger_signs[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $signs);
  return $measurement;
}

/**
 * Returns the activities expected of a CHW encounter with given measurements.
 *
 * @param string $type
 *   The encounter type.
 * @param array $activities
 *   The activities recorded at the encounter, keyed by name.
 * @param array $expected
 *   The activities expected before Health Education and Next Steps are added.
 * @param array $previous_nurse_encounters
 *   The nurse encounters before this one.
 */
function chw_expected($type, array $activities, array $expected = ['danger_signs'], array $previous_nurse_encounters = []) {
  $encounter_data = [
    'encounter_type' => $type,
    'measurements_by_type' => $activities,
    'previous_nurse_encounters_data' => $previous_nurse_encounters,
    'start_date_obj' => new DateTime('2026-01-01'),
  ];
  hedley_reports_prenatal_add_health_education_activity_for_chw($encounter_data, $expected);
  hedley_reports_prenatal_add_next_steps_activities($encounter_data, $expected);
  return $expected;
}

/**
 * Tells which of the given activities are expected.
 */
function expected_among(array $expected, array $activities) {
  return array_values(array_intersect($activities, $expected));
}

$next_steps = [
  'appointment_confirmation',
  'prenatal_send_to_hc',
  'prenatal_follow_up',
];
$recorded = new stdClass();
$no_signs = danger_signs(['none']);
$with_signs = danger_signs(['vaginal-bleeding']);

assert_same(
  expected_among(chw_expected('chw-1', ['danger_signs' => $no_signs]), $next_steps),
  [],
  'chw-1, no danger signs, no Health Education: no Next Steps',
  $passed,
  $failed
);

assert_same(
  expected_among(chw_expected('chw-1', [
    'danger_signs' => $no_signs,
    'prenatal_health_education' => $recorded,
  ]), $next_steps),
  ['appointment_confirmation', 'prenatal_follow_up'],
  'chw-1, no danger signs, Health Education done: Appointment Confirmation and Follow Up',
  $passed,
  $failed
);

assert_same(
  expected_among(chw_expected('chw-1', ['danger_signs' => $with_signs]), $next_steps),
  ['prenatal_send_to_hc', 'prenatal_follow_up'],
  'chw-1, danger signs, no Health Education: Send to HC and Follow Up',
  $passed,
  $failed
);

assert_same(
  // The rules read a missing danger signs record as an undefined index.
  expected_among(@chw_expected('chw-1', []), $next_steps),
  [],
  'chw-1, danger signs not recorded: no Next Steps',
  $passed,
  $failed
);

assert_same(
  expected_among(chw_expected('chw-1', [
    'danger_signs' => $no_signs,
    'prenatal_health_education' => $recorded,
  ], ['danger_signs', 'last_menstrual_period', 'pregnancy_testing']), $next_steps),
  [],
  'chw-1, first visit without LMP and pregnancy testing: no Next Steps',
  $passed,
  $failed
);

assert_same(
  expected_among(chw_expected('chw-1', [
    'danger_signs' => $no_signs,
    'prenatal_health_education' => $recorded,
  ], ['danger_signs', 'last_menstrual_period'], [['id' => 1]]), $next_steps),
  ['appointment_confirmation', 'prenatal_follow_up'],
  'chw-1 after a nurse visit: a missing LMP does not hold Next Steps back',
  $passed,
  $failed
);

assert_same(
  expected_among(chw_expected('chw-2', [
    'danger_signs' => $no_signs,
    'prenatal_health_education' => $recorded,
  ], ['danger_signs', 'birth_plan']), $next_steps),
  [],
  'chw-2, no danger signs, no Birth Plan: no Next Steps',
  $passed,
  $failed
);

foreach (['chw-2', 'chw-3'] as $type) {
  $has_birth_plan = $type == 'chw-2';
  $base_expected = $has_birth_plan ? ['danger_signs', 'birth_plan'] : ['danger_signs'];
  $base_activities = $has_birth_plan ? ['birth_plan' => $recorded] : [];

  assert_same(
    expected_among(chw_expected($type, $base_activities + ['danger_signs' => $no_signs], $base_expected), $next_steps),
    [],
    "$type, no danger signs, no Health Education: no Next Steps",
    $passed,
    $failed
  );

  assert_same(
    expected_among(chw_expected($type, $base_activities + [
      'danger_signs' => $no_signs,
      'prenatal_health_education' => $recorded,
    ], $base_expected), $next_steps),
    ['appointment_confirmation', 'prenatal_follow_up'],
    "$type, no danger signs, Health Education done: Appointment Confirmation and Follow Up",
    $passed,
    $failed
  );

  assert_same(
    expected_among(chw_expected($type, ['danger_signs' => $with_signs]), $next_steps),
    ['prenatal_send_to_hc', 'prenatal_follow_up'],
    "$type, danger signs: Send to HC and Follow Up",
    $passed,
    $failed
  );
}

/**
 * Stands in for Drupal's variable_get().
 *
 * The switch to one Medication activity per supplement happened long before
 * every visit in these tests.
 */
function variable_get($name, $default = NULL) {
  return $name == 'hedley_prenatal_change_medications' ? '2020-01-01' : $default;
}

/**
 * Builds a Medication activity record of one supplement with the given note.
 *
 * The note is 'administered-today' when the supplement was handed over, or a
 * reason it was not, such as 'lack-of-stock' or 'patient-declined'.
 */
function supplement($note) {
  $measurement = new stdClass();
  $measurement->field_administration_note[LANGUAGE_NONE] = [['value' => $note]];
  return $measurement;
}

/**
 * Builds Treatment Review's prenatal medication answer.
 *
 * The signs are what the woman says was received: 'mebendezole',
 * 'deworming-pill', 'iron-and-folic-acid-supplement', or 'none' for "No" to
 * all.
 */
function treatment_review(array $signs) {
  $measurement = new stdClass();
  $measurement->field_medication[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $signs);
  $measurement->field_hiv_treatment[LANGUAGE_NONE] = [];
  $measurement->field_hypertension_treatment[LANGUAGE_NONE] = [];
  $measurement->field_malaria_treatment[LANGUAGE_NONE] = [];
  $measurement->field_anemia_treatment[LANGUAGE_NONE] = [];
  $measurement->field_syphilis_treatment[LANGUAGE_NONE] = [];
  return $measurement;
}

/**
 * Builds Next Steps' medication distribution.
 *
 * The prescribed medication lists what was handed out: 'mebendezole', or
 * 'none' with a non administration reason when Mebendazole was out of stock.
 */
function medication_distribution(array $prescribed, array $non_administration = []) {
  $measurement = new stdClass();
  $measurement->field_prescribed_medication[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $prescribed);
  $measurement->field_non_administration_reason[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $non_administration);
  return $measurement;
}

/**
 * Fills the measurement slots a nurse visit's rules read, leaving them empty.
 */
function nurse_measurements(array $measurements) {
  $slots = [
    'last_menstrual_period',
    'medication',
    'prenatal_calcium',
    'prenatal_fefol',
    'prenatal_folate',
    'prenatal_hiv_test',
    'prenatal_iron',
    'prenatal_mebendazole',
    'prenatal_medication_distribution',
    'prenatal_mental_health',
    'prenatal_mms',
    'prenatal_speciality_care',
    'vitals',
  ];
  return $measurements + array_fill_keys($slots, NULL);
}

/**
 * Builds the data of an earlier nurse visit, held weeks before 2026-06-01.
 */
function earlier_nurse_visit($weeks_ago, array $measurements) {
  $start_date_obj = new DateTime('2026-06-01');
  $start_date_obj->modify("-$weeks_ago weeks");
  return [
    'encounter_type' => 'nurse',
    'start_date_obj' => $start_date_obj,
    'diagnoses' => [],
    'past_diagnoses' => [],
    'measurements_by_type' => nurse_measurements($measurements),
  ];
}

/**
 * Builds the data of a nurse follow-up visit on 2026-06-01.
 *
 * @param int $ega_weeks
 *   The pregnancy's EGA in weeks at this visit, set through the LMP.
 * @param array $earlier_visits
 *   The earlier nurse visits, oldest first, built by earlier_nurse_visit().
 * @param array $measurements
 *   The measurements of this visit, keyed by type.
 */
function nurse_follow_up_visit($ega_weeks, array $earlier_visits, array $measurements = []) {
  $start_date_obj = new DateTime('2026-06-01');
  $lmp_date_obj = clone $start_date_obj;
  $lmp_date_obj->modify("-$ega_weeks weeks");
  return [
    'encounter_type' => 'nurse',
    'start_date_obj' => $start_date_obj,
    'lmp_date' => $lmp_date_obj->format('Y-m-d'),
    'diagnoses' => [],
    'past_diagnoses' => [],
    'measurements_by_type' => nurse_measurements($measurements),
    'previous_nurse_encounters_data' => $earlier_visits,
  ];
}

/**
 * Tells whether the visit is expected to hold the Medication activity's task.
 */
function medication_task_expected(array $encounter_data, $task) {
  $expected = [];
  hedley_reports_prenatal_add_medication_activities($encounter_data, $expected);
  return in_array($task, $expected);
}

/**
 * Tells whether the visit is expected to hold Next Steps' distribution.
 */
function distribution_expected(array $encounter_data) {
  return hedley_reports_prenatal_medication_distribution_expected_per_medication_set($encounter_data);
}

// SUPPLEMENTS AT NURSE FOLLOW-UP VISITS
//
// The Medication activity hands out Mebendazole from 24 weeks. Next Steps'
// medication distribution can hand it out too, after Treatment Review's
// "received Mebendazole?" question; an earlier variation of that question
// asked about a deworming pill. The Completion report must see every route:
// it must not count a visit as missing the Medication activity's Mebendazole,
// or Next Steps' Mebendazole, when it was already handed out or the woman said
// it was received.
//
// Every scenario is a nurse follow-up visit on 2026-06-01, after the switch to
// one Medication activity per supplement. Earlier visits are dated a number of
// weeks before it.
$mebendazole_given = ['prenatal_mebendazole' => supplement('administered-today')];
$mebendazole_declined = ['prenatal_mebendazole' => supplement('patient-declined')];
$mebendazole_out_of_stock = ['prenatal_mebendazole' => supplement('lack-of-stock')];
$handed_out_from_next_steps = ['prenatal_medication_distribution' => medication_distribution(['mebendezole'])];
$out_of_stock_in_next_steps = [
  'prenatal_medication_distribution' => medication_distribution(['none'], ['mebendezole-lack-of-stock']),
];
$said_received_mebendazole = ['medication' => treatment_review(['mebendezole'])];
$said_received_deworming_pill = ['medication' => treatment_review(['deworming-pill'])];
$said_received_nothing = ['medication' => treatment_review(['none'])];
$said_iron_folic_acid = ['medication' => treatment_review(['iron-and-folic-acid-supplement'])];

// The Completion report does not count a visit as missing the Medication
// activity's Mebendazole when it was given from Next Steps, or the woman said
// it was received, at an earlier visit or the current one.
$criterion = 'Medication Mebendazole not missing when given from Next Steps or said received';

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $handed_out_from_next_steps)]), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: handed out from Next Steps at an earlier visit",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [
    earlier_nurse_visit(8, $handed_out_from_next_steps),
    earlier_nurse_visit(4, []),
  ]), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: handed out from Next Steps two visits ago, nothing at the last visit",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $handed_out_from_next_steps), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: handed out from Next Steps at the current visit",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_mebendazole)]), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: she said at an earlier visit that she received Mebendazole",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [
    earlier_nurse_visit(8, $said_received_mebendazole),
    earlier_nurse_visit(4, $said_received_nothing),
  ]), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: she said two visits ago that she received Mebendazole, and No at the last visit",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_mebendazole), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: she says at the current visit that she received Mebendazole",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_deworming_pill)]), 'prenatal_mebendazole'),
  FALSE,
  "$criterion: she said at an earlier visit that she received a deworming pill",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $mebendazole_given)]), 'prenatal_mebendazole'),
  FALSE,
  "guard: $criterion: given through Medication at an earlier visit",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])]), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: nothing at the earlier visit, 30 weeks: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(24, [earlier_nurse_visit(4, [])]), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: nothing at the earlier visit, exactly 24 weeks: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(23, [earlier_nurse_visit(4, $said_received_nothing)]), 'prenatal_mebendazole'),
  FALSE,
  "guard: $criterion: 23 weeks: not expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $out_of_stock_in_next_steps)]), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: out of stock in Next Steps at an earlier visit: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $out_of_stock_in_next_steps), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: out of stock in Next Steps at the current visit: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_nothing)], $said_received_nothing), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: she answered No at the earlier visit and at the current one: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_iron_folic_acid)]), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: she said at an earlier visit that she takes iron / folic acid only: expected",
  $passed,
  $failed
);

assert_same(
  medication_task_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $mebendazole_declined)]), 'prenatal_mebendazole'),
  TRUE,
  "guard: $criterion: declined in Medication at an earlier visit: expected",
  $passed,
  $failed
);

// Saying in Treatment Review that the woman takes iron / folic acid does not
// stop Fefol, iron or folate being offered, so the report keeps expecting
// them.
foreach (['prenatal_fefol', 'prenatal_iron', 'prenatal_folate'] as $task) {
  assert_same(
    medication_task_expected(nurse_follow_up_visit(12, [earlier_nurse_visit(4, $said_iron_folic_acid)], $said_iron_folic_acid), $task),
    TRUE,
    "guard: iron / folic acid said at an earlier visit and the current one: $task expected",
    $passed,
    $failed
  );
}

// The Completion report does not expect Mebendazole in the Next Steps
// medication distribution once it was given through Medication at an earlier
// visit or the current one, or the woman said at an earlier visit that it was
// received. No diagnosis is set, so Mebendazole is the only medication set
// that can make the distribution expected.
$criterion = 'Next Steps Mebendazole not expected once given through Medication or said received earlier';

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $mebendazole_given)], $said_received_nothing)),
  FALSE,
  "$criterion: given through Medication at an earlier visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [
    earlier_nurse_visit(8, $mebendazole_given),
    earlier_nurse_visit(4, $said_received_nothing),
  ], $said_received_nothing)),
  FALSE,
  "$criterion: given through Medication two visits ago, No at the last visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_given + $said_received_nothing)),
  FALSE,
  "$criterion: given through Medication at the current visit, she answered No",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_given)),
  FALSE,
  "$criterion: given through Medication at the current visit, Treatment Review not answered",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_mebendazole)], $said_received_nothing)),
  FALSE,
  "$criterion: she said at an earlier visit that she received Mebendazole",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [
    earlier_nurse_visit(8, $said_received_mebendazole),
    earlier_nurse_visit(4, $said_received_nothing),
  ], $said_received_nothing)),
  FALSE,
  "$criterion: she said two visits ago that she received Mebendazole, and No at the last visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_deworming_pill)], $said_received_nothing)),
  FALSE,
  "guard: $criterion: she said at an earlier visit that she received a deworming pill",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $handed_out_from_next_steps)], $said_received_nothing)),
  FALSE,
  "guard: $criterion: handed out from Next Steps at an earlier visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_mebendazole)),
  FALSE,
  "guard: $criterion: she says at the current visit that she received Mebendazole",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_nothing)),
  TRUE,
  "guard: $criterion: nothing earlier, she answers No: expected",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $mebendazole_declined)], $said_received_nothing)),
  TRUE,
  "guard: $criterion: declined in Medication at an earlier visit, she answers No: expected",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_out_of_stock + $said_received_nothing)),
  TRUE,
  "guard: $criterion: out of stock in Medication at the current visit, she answers No: expected",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_iron_folic_acid)], $said_received_nothing)),
  TRUE,
  "guard: $criterion: she said at an earlier visit that she takes iron / folic acid only: expected",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(23, [earlier_nurse_visit(4, [])], $said_received_nothing)),
  FALSE,
  "guard: $criterion: 23 weeks: not expected",
  $passed,
  $failed
);

/**
 * Builds the data of a nurse visit, after earlier visits that gave doses.
 *
 * @param string $visit_date
 *   The day of the visit, as Y-m-d.
 * @param array $doses
 *   The tetanus doses given, each at its own earlier visit, keyed by dose,
 *   like ['dose-1' => '2023-06-01'].
 */
function tetanus_visit($visit_date, array $doses) {
  $earlier_visits = [];
  foreach ($doses as $dose => $date) {
    $immunisation = new stdClass();
    $immunisation->field_administered_doses[LANGUAGE_NONE] = [['value' => $dose]];
    $immunisation->field_administration_dates[LANGUAGE_NONE] = [['value' => "$date 00:00:00"]];
    $earlier_visits[] = [
      'encounter_type' => 'nurse',
      'start_date_obj' => new DateTime($date),
      'diagnoses' => [],
      'measurements_by_type' => nurse_measurements(['prenatal_tetanus_immunisation' => $immunisation]),
    ];
  }

  return [
    'encounter_type' => 'nurse',
    'start_date_obj' => new DateTime($visit_date),
    'previous_nurse_encounters_data' => $earlier_visits,
  ];
}

/**
 * Tells whether a nurse visit expects the tetanus immunisation.
 */
function tetanus_expected($visit_date, array $doses) {
  $expected = [];
  hedley_reports_prenatal_add_immunisation_activities(tetanus_visit($visit_date, $doses), $expected);
  return in_array('prenatal_tetanus_immunisation', $expected, TRUE);
}

/**
 * Checks that the next tetanus dose is due on a day, and not the day before.
 */
function assert_tetanus_due_on(array $doses, $due_date, $case, &$passed, &$failed) {
  $day_before = (new DateTime($due_date))->modify('-1 day')->format('Y-m-d');
  $result = [
    tetanus_expected($day_before, $doses),
    tetanus_expected($due_date, $doses),
  ];
  assert_same($result, [FALSE, TRUE], $case, $passed, $failed);
}

// Prenatal tetanus doses given on the 29th to the 31st. Dose 3 follows dose 2
// by 6 months, and doses 4 and 5 follow by 12 months. The app adds the months
// and stops on the last day of a shorter month: dose 3 given on 29 February
// 2024 makes dose 4 due on 28 February 2025, not 1 March. The report must
// expect it from the same day, or a skipped dose in the days between is not
// counted as missing.
$three_tetanus_doses = [
  'dose-1' => '2023-06-01',
  'dose-2' => '2023-06-29',
  'dose-3' => '2024-02-29',
];

// Criterion: dose 3 given on 2024-02-29 makes dose 4 expected from
// 2025-02-28.
assert_tetanus_due_on($three_tetanus_doses, '2025-02-28', 'A prenatal tetanus dose 3 given on 2024-02-29: dose 4 is expected from 2025-02-28', $passed, $failed);
assert_same(tetanus_expected('2025-03-01', $three_tetanus_doses), TRUE, 'guard: dose 3 given on 2024-02-29: dose 4 is still expected on 2025-03-01', $passed, $failed);

// Boundaries: dose 4 to dose 5, also 12 months; dose 2 to dose 3, 6 months,
// from the 31st into February and into a 30-day month. Each dose has its own
// date, since the report pairs doses and dates by their distinct values.
$four_tetanus_doses = [
  'dose-1' => '2022-06-01',
  'dose-2' => '2022-06-29',
  'dose-3' => '2023-02-15',
  'dose-4' => '2024-02-29',
];
assert_tetanus_due_on($four_tetanus_doses, '2025-02-28', 'Boundary: tetanus dose 4 given on 2024-02-29: dose 5 is expected from 2025-02-28', $passed, $failed);
assert_tetanus_due_on(['dose-1' => '2025-07-01', 'dose-2' => '2025-08-31'], '2026-02-28', 'Boundary: tetanus dose 2 given on 2025-08-31: dose 3 is expected from 2026-02-28', $passed, $failed);
assert_tetanus_due_on(['dose-1' => '2025-03-01', 'dose-2' => '2025-03-31'], '2025-09-30', 'Boundary: tetanus dose 2 given on 2025-03-31: dose 3 is expected from 2025-09-30', $passed, $failed);
assert_tetanus_due_on(['dose-1' => '2023-07-01', 'dose-2' => '2023-08-31'], '2024-02-29', 'Boundary: tetanus dose 2 given on 2023-08-31: dose 3 is expected from 2024-02-29, a leap year', $passed, $failed);

// Criterion: a dose given on the 1st to the 28th is due on the same day of
// the month as before. 28 February 2023 is the last day of its month, but
// still the 28th, so dose 4 is due on 28 February 2024, not the 29th.
$dose_3_on_28_february = [
  'dose-1' => '2022-06-01',
  'dose-2' => '2022-06-29',
  'dose-3' => '2023-02-28',
];
assert_tetanus_due_on($dose_3_on_28_february, '2024-02-28', 'A dose given on the 1st to the 28th is due on the same day of the month as before: tetanus dose 3 given on 2023-02-28 makes dose 4 due on 2024-02-28', $passed, $failed);
assert_tetanus_due_on(['dose-1' => '2025-07-01', 'dose-2' => '2025-08-15'], '2026-02-15', 'guard: tetanus dose 2 given on 2025-08-15 makes dose 3 due on 2026-02-15', $passed, $failed);

// Criterion: intervals in days or weeks are unchanged. Dose 2 follows dose 1
// by 4 weeks, which from the 31st is not the last day of the next month.
assert_tetanus_due_on(['dose-1' => '2025-08-31'], '2025-09-28', 'Intervals in days or weeks are unchanged: tetanus dose 1 given on 2025-08-31 makes dose 2 due on 2025-09-28', $passed, $failed);
assert_tetanus_due_on(['dose-1' => '2025-01-31'], '2025-02-28', 'guard: tetanus dose 1 given on 2025-01-31 makes dose 2 due on 2025-02-28', $passed, $failed);

// Guards: no dose yet is expected, and five doses complete the course.
assert_same(tetanus_expected('2025-02-28', []), TRUE, 'guard: tetanus with no dose given is expected', $passed, $failed);
assert_same(tetanus_expected('2040-01-01', $three_tetanus_doses + ['dose-4' => '2025-02-28', 'dose-5' => '2026-02-28']), FALSE, 'guard: five tetanus doses complete the course', $passed, $failed);

/**
 * Builds the data of a CHW visit on 2026-06-01, at the given EGA in weeks.
 *
 * The measurements are filled in like a nurse visit's, so that a Treatment
 * Review answer handed in can only be ignored because of the encounter type.
 */
function chw_visit($type, $ega_weeks, array $measurements = []) {
  $encounter_data = nurse_follow_up_visit($ega_weeks, [earlier_nurse_visit(4, [])], $measurements);
  $encounter_data['encounter_type'] = $type;
  return $encounter_data;
}

/**
 * Returns the visit data with the given diagnoses made at it.
 */
function with_diagnoses(array $encounter_data, array $diagnoses) {
  $encounter_data['diagnoses'] = $diagnoses;
  return $encounter_data;
}

/**
 * Builds the HIV test record with the given follow up answers.
 *
 * 'hiv-program-hc' says there is an HIV program at the health center; any
 * other answer, such as 'none', says there is not.
 */
function hiv_test(array $signs) {
  $measurement = new stdClass();
  $measurement->field_hiv_signs[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $signs);
  return $measurement;
}

// NEXT STEPS MEBENDAZOLE AND TREATMENT REVIEW
//
// Next Steps offers Mebendazole at a nurse visit from 24 weeks only once
// Treatment Review was answered and does not say Mebendazole was received.
// Treatment Review is held at follow-up nurse visits only, so a first nurse
// visit is never offered Mebendazole there. The Completion report must not
// count such a visit as missing Next Steps' medication distribution, while
// other medicines keep making the distribution expected at a first visit.
//
// A first nurse visit is a nurse visit with no earlier nurse visits: CHW
// visits before it are not part of previous_nurse_encounters_data.
//
// Treatment Review saved without an answer to the prenatal medication
// questions: only the HIV treatment part was filled in. In Drupal an empty
// field loads as an empty array, without the language key.
$treatment_review_without_medication_answer = treatment_review([]);
$treatment_review_without_medication_answer->field_medication = [];
$treatment_review_without_medication_answer->field_hiv_treatment[LANGUAGE_NONE] = [['value' => 'medicine-pmtct']];
$medication_question_not_answered = ['medication' => $treatment_review_without_medication_answer];
$said_received_mebendazole_and_iron = ['medication' => treatment_review(['iron-and-folic-acid-supplement', 'mebendezole'])];

// Criterion 1.
$criterion = 'A first nurse visit at 24 weeks or later is not charged with a Next Steps medication handout for Mebendazole';

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [])),
  FALSE,
  "$criterion: first visit at 30 weeks, Mebendazole not given in Medication",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(24, [])),
  FALSE,
  "$criterion: first visit at exactly 24 weeks",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [], $mebendazole_out_of_stock)),
  FALSE,
  "$criterion: first visit at 30 weeks, Mebendazole out of stock in Medication",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [], $mebendazole_declined)),
  FALSE,
  "$criterion: first visit at 30 weeks, Mebendazole declined in Medication",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [], $mebendazole_given)),
  FALSE,
  "guard: $criterion: first visit at 30 weeks, Mebendazole given in Medication",
  $passed,
  $failed
);

// Criterion 2.
$criterion = 'A follow-up nurse visit at 24 weeks or later is charged when Treatment Review says Mebendazole was not received, none was given or reported at an earlier visit, and none was handed over at this visit';

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_nothing)),
  TRUE,
  "guard: $criterion: 30 weeks, she answers No to every medicine",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(24, [earlier_nurse_visit(4, [])], $said_received_nothing)),
  TRUE,
  "guard: $criterion: exactly 24 weeks, she answers No to every medicine",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_iron_folic_acid)),
  TRUE,
  "guard: $criterion: 30 weeks, she received iron / folic acid but not Mebendazole",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [
    earlier_nurse_visit(8, $said_received_nothing),
    earlier_nurse_visit(4, $said_received_nothing),
  ], $said_received_nothing)),
  TRUE,
  "guard: $criterion: 30 weeks, she answered No at two earlier visits too",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_declined + $said_received_nothing)),
  TRUE,
  "guard: $criterion: 30 weeks, Mebendazole declined in Medication at this visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_out_of_stock + $said_received_nothing)),
  TRUE,
  "guard: $criterion: 30 weeks, Mebendazole out of stock in Medication at this visit",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_given + $said_received_nothing)),
  FALSE,
  "guard: $criterion: 30 weeks, Mebendazole handed over in Medication at this visit: not charged",
  $passed,
  $failed
);

// Criterion 3.
$criterion = 'The same follow-up visit is not charged when Treatment Review says Mebendazole was received';

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_mebendazole)),
  FALSE,
  "guard: $criterion: she received Mebendazole only",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $said_received_mebendazole_and_iron)),
  FALSE,
  "guard: $criterion: she received Mebendazole and iron / folic acid",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_out_of_stock + $said_received_mebendazole)),
  FALSE,
  "guard: $criterion: she received Mebendazole, and Medication recorded it out of stock",
  $passed,
  $failed
);

// Criterion 4.
$criterion = 'A follow-up visit whose Treatment Review is not answered is not charged for Mebendazole';

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])])),
  FALSE,
  "$criterion: no Treatment Review record at 30 weeks",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(24, [earlier_nurse_visit(4, [])])),
  FALSE,
  "$criterion: no Treatment Review record at exactly 24 weeks",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $medication_question_not_answered)),
  FALSE,
  "$criterion: Treatment Review saved without the prenatal medication answer",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, [])], $mebendazole_out_of_stock)),
  FALSE,
  "$criterion: no Treatment Review record, Mebendazole out of stock in Medication",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $said_received_nothing)])),
  FALSE,
  "$criterion: no Treatment Review record, she answered No at the earlier visit",
  $passed,
  $failed
);

// Criterion 5.
$criterion = 'Mebendazole given at an earlier visit, through Medication or Next Steps, or reported at an earlier visit: not charged';

$earlier_routes = [
  'given through Medication' => $mebendazole_given,
  'handed out from Next Steps' => $handed_out_from_next_steps,
  'reported received in Treatment Review' => $said_received_mebendazole,
  'deworming pill reported received in Treatment Review' => $said_received_deworming_pill,
];
foreach ($earlier_routes as $route => $earlier_measurements) {
  assert_same(
    distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $earlier_measurements)], $said_received_nothing)),
    FALSE,
    "guard: $criterion: $route at the last visit, she answers No now",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(nurse_follow_up_visit(30, [
      earlier_nurse_visit(8, $earlier_measurements),
      earlier_nurse_visit(4, $said_received_nothing),
    ], $said_received_nothing)),
    FALSE,
    "guard: $criterion: $route two visits ago, she answered No at the last visit and now",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(nurse_follow_up_visit(30, [earlier_nurse_visit(4, $earlier_measurements)])),
    FALSE,
    "guard: $criterion: $route at the last visit, Treatment Review not answered now",
    $passed,
    $failed
  );
}

// Criterion 6.
$criterion = 'Before 24 weeks, and at CHW visits: not charged';

assert_same(
  distribution_expected(nurse_follow_up_visit(23, [])),
  FALSE,
  "guard: $criterion: first nurse visit at 23 weeks",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(23, [earlier_nurse_visit(4, [])], $said_received_nothing)),
  FALSE,
  "guard: $criterion: follow-up nurse visit at 23 weeks, she answers No",
  $passed,
  $failed
);

assert_same(
  distribution_expected(nurse_follow_up_visit(23, [earlier_nurse_visit(4, [])])),
  FALSE,
  "guard: $criterion: follow-up nurse visit at 23 weeks, Treatment Review not answered",
  $passed,
  $failed
);

foreach (['chw-1', 'chw-2', 'chw-3', 'chw-postpartum'] as $type) {
  assert_same(
    distribution_expected(chw_visit($type, 30)),
    FALSE,
    "guard: $criterion: $type at 30 weeks",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(chw_visit($type, 30, $said_received_nothing)),
    FALSE,
    "guard: $criterion: $type at 30 weeks, with a Treatment Review answer of No",
    $passed,
    $failed
  );
}

// Criterion 7.
$criterion = 'Other medicines at a first visit, such as anaemia, HIV and gonorrhea treatment, are charged as before';

// At a first visit there is no Treatment Review record.
foreach ([30, 20] as $ega_weeks) {
  assert_same(
    distribution_expected(with_diagnoses(nurse_follow_up_visit($ega_weeks, []), ['anemia'])),
    TRUE,
    "guard: $criterion: moderate anaemia at a first visit at $ega_weeks weeks",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(with_diagnoses(nurse_follow_up_visit($ega_weeks, [], ['prenatal_hiv_test' => hiv_test(['none'])]), ['hiv'])),
    TRUE,
    "guard: $criterion: HIV, no HIV program at the health center, at a first visit at $ega_weeks weeks",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(with_diagnoses(nurse_follow_up_visit($ega_weeks, []), ['gonorrhea'])),
    TRUE,
    "guard: $criterion: gonorrhea at a first visit at $ega_weeks weeks",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(with_diagnoses(nurse_follow_up_visit($ega_weeks, []), ['partner-hiv'])),
    TRUE,
    "guard: $criterion: discordant partnership at a first visit at $ega_weeks weeks",
    $passed,
    $failed
  );

  assert_same(
    distribution_expected(with_diagnoses(nurse_follow_up_visit($ega_weeks, []), ['trichomonas-or-bv'])),
    TRUE,
    "guard: $criterion: trichomonas or bacterial vaginosis at a first visit at $ega_weeks weeks",
    $passed,
    $failed
  );
}

assert_same(
  distribution_expected(with_diagnoses(nurse_follow_up_visit(30, [], ['prenatal_hiv_test' => hiv_test(['hiv-program-hc'])]), ['hiv'])),
  FALSE,
  "$criterion: HIV with an HIV program at the health center, at a first visit at 30 weeks: no medicine, so not charged",
  $passed,
  $failed
);

/**
 * Builds Speciality Care's record.
 *
 * The signs are the programs the woman is enrolled in, 'arv' and 'ncd', or
 * 'none' when the woman is in neither of the programs asked about.
 */
function speciality_care(array $signs) {
  $measurement = new stdClass();
  $measurement->field_speciality_care_signs[LANGUAGE_NONE] = array_map(function ($sign) {
    return ['value' => $sign];
  }, $signs);
  return $measurement;
}

/**
 * Builds the HIV test record of an earlier visit with the given note.
 *
 * 'known-as-positive' says the woman already knew of the HIV, so no test was
 * run and no diagnosis was made at the visit.
 */
function earlier_hiv_test($execution_note) {
  $measurement = hiv_test([]);
  $measurement->field_test_execution_note[LANGUAGE_NONE] = [['value' => $execution_note]];
  return $measurement;
}

/**
 * Builds the mental health record, by whether the HC has a specialist.
 */
function mental_health($specialist_at_hc) {
  $measurement = new stdClass();
  $measurement->field_specialist_at_hc[LANGUAGE_NONE] = [['value' => $specialist_at_hc]];
  return $measurement;
}

/**
 * Builds the LMP record of a woman not confident of the date.
 *
 * The reason is NULL when it was not given.
 */
function lmp_not_confident($reason) {
  $measurement = new stdClass();
  $measurement->field_confident[LANGUAGE_NONE] = [['value' => '0']];
  $measurement->field_not_confident_reason = empty($reason) ? [] : [LANGUAGE_NONE => [['value' => $reason]]];
  return $measurement;
}

/**
 * Returns the visit data with the given diagnoses reported from lab history.
 *
 * They come from a result entered at the visit for a test made before it, and
 * are kept apart from the diagnoses made at the visit.
 */
function with_reported_diagnoses(array $encounter_data, array $diagnoses) {
  $encounter_data['past_diagnoses'] = $diagnoses;
  return $encounter_data;
}

/**
 * Builds the data of a nurse's postpartum visit on 2026-06-01.
 *
 * @param array $earlier_visits
 *   The earlier nurse visits, oldest first, built by earlier_nurse_visit().
 * @param array $measurements
 *   The measurements of this visit, keyed by type.
 */
function postpartum_visit(array $earlier_visits, array $measurements = []) {
  $encounter_data = nurse_follow_up_visit(44, $earlier_visits, $measurements);
  $encounter_data['encounter_type'] = 'nurse-postpartum';
  return $encounter_data;
}

/**
 * Returns the activities the referral rules add for a nurse visit.
 */
function referral_activities(array $encounter_data) {
  $expected = [];
  hedley_reports_prenatal_add_referral_activity_for_nurse($encounter_data, $expected);
  return $expected;
}

/**
 * Tells whether a nurse visit is expected to hold the referral.
 */
function referral_expected(array $encounter_data) {
  return in_array('prenatal_send_to_hc', referral_activities($encounter_data), TRUE);
}

// REFERRAL TO THE ARV AND NCD PROGRAMS AFTER DELIVERY
//
// At a nurse's postpartum visit, Speciality Care asks whether the woman is
// enrolled in the ARV program, when HIV or a discordant partnership was found
// earlier in the pregnancy, and in the NCD program, when hypertension,
// preeclampsia or diabetes was. A woman is referred to each program asked about
// where the answer is "not enrolled". The stored answer holds the programs the
// woman IS enrolled in, so 'none' is the answer that needs the referral.
//
// Diabetes counts also when it was only reported from lab history at an earlier
// visit. HIV, hypertension and preeclampsia reported that way do not count.
//
// Every scenario is a visit on 2026-06-01 with nothing else that calls for a
// referral, unless it says otherwise.
$enrolled_in_arv = ['prenatal_speciality_care' => speciality_care(['arv'])];
$enrolled_in_ncd = ['prenatal_speciality_care' => speciality_care(['ncd'])];
$enrolled_in_both = ['prenatal_speciality_care' => speciality_care(['arv', 'ncd'])];
$enrolled_in_none = ['prenatal_speciality_care' => speciality_care(['none'])];
// The record exists, but holds no answer. In Drupal an empty field loads as an
// empty array, without the language key.
$speciality_care_without_answer = speciality_care([]);
$speciality_care_without_answer->field_speciality_care_signs = [];

$arv_diagnoses = [
  'hiv',
  'hiv-recurrent',
  'partner-hiv',
  'partner-hiv-recurrent',
];
$diabetes_diagnoses = [
  'diabetes-initial',
  'diabetes',
  'gestational-diabetes-initial',
  'gestational-diabetes',
];
$hypertension_and_preeclampsia_diagnoses = [
  'chronic-hypertension-immediate',
  'chronic-hypertension-recheck',
  'gestational-hypertension-immediate',
  'gestational-hypertension-recheck',
  'moderate-preeclampsia-initial',
  'moderate-preeclampsia-initial-ega-37+',
  'moderate-preeclampsia-recurrent',
  'moderate-preeclampsia-recurrent-ega-37+',
  'severe-preeclampsia-initial',
  'severe-preeclampsia-initial-ega-37+',
  'severe-preeclampsia-recurrent',
  'severe-preeclampsia-recurrent-ega-37+',
];
$ncd_diagnoses = array_merge($hypertension_and_preeclampsia_diagnoses, $diabetes_diagnoses);

// One program asked about: the earlier visits that make Speciality Care ask,
// with the answer of a woman who is enrolled in that program.
$one_program_asked = [];
foreach ($arv_diagnoses as $diagnosis) {
  $one_program_asked["ARV asked about, $diagnosis at the last visit"] = [
    [with_diagnoses(earlier_nurse_visit(8, []), [$diagnosis])],
    $enrolled_in_arv,
  ];
}
foreach ($ncd_diagnoses as $diagnosis) {
  $one_program_asked["NCD asked about, $diagnosis at the last visit"] = [
    [with_diagnoses(earlier_nurse_visit(8, []), [$diagnosis])],
    $enrolled_in_ncd,
  ];
}
foreach ($diabetes_diagnoses as $diagnosis) {
  $one_program_asked["NCD asked about, $diagnosis reported from lab history at the last visit"] = [
    [with_reported_diagnoses(earlier_nurse_visit(8, []), [$diagnosis])],
    $enrolled_in_ncd,
  ];
}
$one_program_asked += [
  'NCD asked about, diabetes reported from lab history two visits ago, nothing at the last visit' => [
    [
      with_reported_diagnoses(earlier_nurse_visit(16, []), ['diabetes']),
      earlier_nurse_visit(8, []),
    ],
    $enrolled_in_ncd,
  ],
  'ARV asked about, known as HIV positive at the last visit' => [
    [earlier_nurse_visit(8, ['prenatal_hiv_test' => earlier_hiv_test('known-as-positive')])],
    $enrolled_in_arv,
  ],
  'ARV asked about, HIV found two visits ago, nothing at the last visit' => [
    [
      with_diagnoses(earlier_nurse_visit(16, ['prenatal_hiv_test' => earlier_hiv_test('run-today')]), ['hiv']),
      earlier_nurse_visit(8, []),
    ],
    $enrolled_in_arv,
  ],
  'ARV asked about, nothing at the first visit, HIV found at the last one' => [
    [
      earlier_nurse_visit(16, ['prenatal_hiv_test' => earlier_hiv_test('run-today')]),
      with_diagnoses(earlier_nurse_visit(8, []), ['hiv']),
    ],
    $enrolled_in_arv,
  ],
  'NCD asked about, hypertension found two visits ago, nothing at the last visit' => [
    [
      with_diagnoses(earlier_nurse_visit(16, []), ['gestational-hypertension-immediate']),
      earlier_nurse_visit(8, []),
    ],
    $enrolled_in_ncd,
  ],
  'NCD asked about, nothing at the first visit, hypertension and diabetes found at the last one' => [
    [
      earlier_nurse_visit(16, []),
      with_diagnoses(earlier_nurse_visit(8, []), ['gestational-hypertension-immediate', 'gestational-diabetes']),
    ],
    $enrolled_in_ncd,
  ],
];

// Both programs asked about.
$both_programs_asked = [
  'HIV and hypertension at the same visit' => [
    with_diagnoses(earlier_nurse_visit(8, []), ['hiv', 'gestational-hypertension-immediate']),
  ],
  'HIV at the first visit, diabetes at the last one' => [
    with_diagnoses(earlier_nurse_visit(16, []), ['hiv']),
    with_diagnoses(earlier_nurse_visit(8, []), ['gestational-diabetes']),
  ],
  'preeclampsia at the first visit, discordant partnership at the last one' => [
    with_diagnoses(earlier_nurse_visit(16, []), ['moderate-preeclampsia-initial']),
    with_diagnoses(earlier_nurse_visit(8, []), ['partner-hiv']),
  ],
  'known as HIV positive at the first visit, hypertension at the last one' => [
    earlier_nurse_visit(16, ['prenatal_hiv_test' => earlier_hiv_test('known-as-positive')]),
    with_diagnoses(earlier_nurse_visit(8, []), ['chronic-hypertension-recheck']),
  ],
  'HIV at the first visit, diabetes reported from lab history at the last one' => [
    with_diagnoses(earlier_nurse_visit(16, []), ['hiv']),
    with_reported_diagnoses(earlier_nurse_visit(8, []), ['diabetes']),
  ],
];

// Criterion 1.
$criterion = 'If she is not enrolled in the program asked about, the referral is expected';

foreach ($one_program_asked as $case => $scenario) {
  $earlier_visits = $scenario[0];
  assert_same(
    referral_expected(postpartum_visit($earlier_visits, $enrolled_in_none)),
    TRUE,
    "$criterion: $case",
    $passed,
    $failed
  );
}

// In neither of two programs: one referral activity covers both.
foreach ($both_programs_asked as $case => $earlier_visits) {
  assert_same(
    referral_activities(postpartum_visit($earlier_visits, $enrolled_in_none)),
    ['prenatal_send_to_hc'],
    "$criterion: both programs asked about, she is in neither, expected once: $case",
    $passed,
    $failed
  );
}

// The answer of this visit decides, not the one of an earlier postpartum visit.
$hiv_visit = with_diagnoses(earlier_nurse_visit(16, []), ['hiv']);
$earlier_postpartum_visit = ['encounter_type' => 'nurse-postpartum'];

assert_same(
  referral_expected(postpartum_visit([
    $hiv_visit,
    $earlier_postpartum_visit + earlier_nurse_visit(2, $enrolled_in_arv),
  ], $enrolled_in_none)),
  TRUE,
  "$criterion: enrolled in ARV at the earlier postpartum visit, not enrolled now",
  $passed,
  $failed
);

// Criterion 2.
$criterion = 'If she is enrolled in it, that program does not call for a referral';

foreach ($one_program_asked as $case => $scenario) {
  $earlier_visits = $scenario[0];
  $enrolled = $scenario[1];
  assert_same(
    referral_expected(postpartum_visit($earlier_visits, $enrolled)),
    FALSE,
    "$criterion: $case",
    $passed,
    $failed
  );
}

foreach ($both_programs_asked as $case => $earlier_visits) {
  assert_same(
    referral_expected(postpartum_visit($earlier_visits, $enrolled_in_both)),
    FALSE,
    "$criterion: both programs asked about, she is in both: $case",
    $passed,
    $failed
  );
}

assert_same(
  referral_expected(postpartum_visit([
    $hiv_visit,
    $earlier_postpartum_visit + earlier_nurse_visit(2, $enrolled_in_none),
  ], $enrolled_in_arv)),
  FALSE,
  "$criterion: not enrolled in ARV at the earlier postpartum visit, enrolled now",
  $passed,
  $failed
);

// Criterion 3. One activity stands for every referral, so the result does not
// say which program it is for. With criterion 2 it can only be the other one:
// the program the woman is enrolled in does not call for a referral.
$criterion = 'If both programs are asked about and she is enrolled in only one, the referral is expected for the other';

foreach ($both_programs_asked as $case => $earlier_visits) {
  assert_same(
    referral_activities(postpartum_visit($earlier_visits, $enrolled_in_arv)),
    ['prenatal_send_to_hc'],
    "$criterion: enrolled in ARV only: $case",
    $passed,
    $failed
  );

  assert_same(
    referral_activities(postpartum_visit($earlier_visits, $enrolled_in_ncd)),
    ['prenatal_send_to_hc'],
    "$criterion: enrolled in NCD only: $case",
    $passed,
    $failed
  );
}

// Criterion 4.
$criterion = 'If Speciality Care was not filled in, it does not call for a referral';

$speciality_care_asked = $both_programs_asked;
foreach ($one_program_asked as $case => $scenario) {
  $speciality_care_asked[$case] = $scenario[0];
}
foreach ($speciality_care_asked as $case => $earlier_visits) {
  assert_same(
    referral_expected(postpartum_visit($earlier_visits)),
    FALSE,
    "guard: $criterion: no record: $case",
    $passed,
    $failed
  );

  assert_same(
    referral_expected(postpartum_visit($earlier_visits, ['prenatal_speciality_care' => $speciality_care_without_answer])),
    FALSE,
    "guard: $criterion: a record without an answer: $case",
    $passed,
    $failed
  );
}

assert_same(
  referral_expected(postpartum_visit([
    $hiv_visit,
    $earlier_postpartum_visit + earlier_nurse_visit(2, $enrolled_in_none),
  ])),
  FALSE,
  "guard: $criterion: not enrolled at the earlier postpartum visit, no record now",
  $passed,
  $failed
);

// Speciality Care is not asked without a reason, so it is not filled in.
assert_same(
  referral_expected(postpartum_visit([])),
  FALSE,
  "guard: $criterion: no earlier nurse visits",
  $passed,
  $failed
);

$other_diagnoses_visit = with_diagnoses(earlier_nurse_visit(8, []), ['anemia', 'gonorrhea']);

assert_same(
  referral_expected(postpartum_visit([$other_diagnoses_visit])),
  FALSE,
  "guard: $criterion: only other diagnoses earlier in the pregnancy",
  $passed,
  $failed
);

// A visit before delivery does not hold Speciality Care.
foreach ($both_programs_asked as $case => $earlier_visits) {
  assert_same(
    referral_expected(nurse_follow_up_visit(30, $earlier_visits)),
    FALSE,
    "guard: $criterion: a visit before delivery: $case",
    $passed,
    $failed
  );
}

// HIV, hypertension and preeclampsia reported from lab history only.
$criterion = 'HIV, hypertension and preeclampsia only reported from lab history do not call for a referral';

foreach (array_merge($arv_diagnoses, $hypertension_and_preeclampsia_diagnoses) as $diagnosis) {
  $reported_visit = with_reported_diagnoses(earlier_nurse_visit(8, []), [$diagnosis]);

  assert_same(
    referral_expected(postpartum_visit([$reported_visit])),
    FALSE,
    "guard: $criterion: no Speciality Care record: $diagnosis",
    $passed,
    $failed
  );

  assert_same(
    referral_expected(postpartum_visit([$reported_visit], $enrolled_in_none)),
    FALSE,
    "guard: $criterion: Speciality Care says enrolled in neither program: $diagnosis",
    $passed,
    $failed
  );
}

// Speciality Care is asked for the other program only, and the woman is
// enrolled in that one. The reported diagnosis does not add its own program.
foreach ($arv_diagnoses as $diagnosis) {
  assert_same(
    referral_expected(postpartum_visit([
      with_reported_diagnoses(earlier_nurse_visit(8, []), [$diagnosis, 'diabetes']),
    ], $enrolled_in_ncd)),
    FALSE,
    "guard: $criterion: $diagnosis and diabetes reported, enrolled in NCD",
    $passed,
    $failed
  );
}
foreach ($hypertension_and_preeclampsia_diagnoses as $diagnosis) {
  assert_same(
    referral_expected(postpartum_visit([
      with_reported_diagnoses(with_diagnoses(earlier_nurse_visit(8, []), ['hiv']), [$diagnosis]),
    ], $enrolled_in_arv)),
    FALSE,
    "$criterion: HIV diagnosed and $diagnosis reported, enrolled in ARV",
    $passed,
    $failed
  );
}

// Criterion 5.
$criterion = 'The other reasons for a referral do not change: hospital, mental health, ultrasound, or HIV diagnosed at the same visit';

// The diagnoses and the measurements of the visit itself.
$other_reasons = [
  'hospital' => [['postpartum-infection'], []],
  'mental health diagnosis, no specialist at the health center' => [
    ['depression-possible'],
    ['prenatal_mental_health' => mental_health('0')],
  ],
  'mental health specialist at the health center' => [
    ['depression-possible'],
    ['prenatal_mental_health' => mental_health('1')],
  ],
  'ultrasound, as she can not remember the LMP' => [
    [],
    ['last_menstrual_period' => lmp_not_confident('can-not-remember-dates')],
  ],
  'HIV diagnosed at the same visit, with an HIV program at the health center' => [
    ['hiv'],
    ['prenatal_hiv_test' => hiv_test(['hiv-program-hc'])],
  ],
];
foreach ($other_reasons as $reason => $visit) {
  $diagnoses = $visit[0];
  $measurements = $visit[1];
  assert_same(
    referral_activities(with_diagnoses(postpartum_visit([], $measurements), $diagnoses)),
    ['prenatal_send_to_hc'],
    "guard: $criterion: $reason, Speciality Care not asked",
    $passed,
    $failed
  );

  assert_same(
    referral_activities(with_diagnoses(nurse_follow_up_visit(30, [], $measurements), $diagnoses)),
    ['prenatal_send_to_hc'],
    "guard: $criterion: $reason, at a first visit before delivery",
    $passed,
    $failed
  );

  // Being enrolled removes that program's reason only.
  foreach ($both_programs_asked as $case => $earlier_visits) {
    assert_same(
      referral_activities(with_diagnoses(postpartum_visit($earlier_visits, $measurements + $enrolled_in_both), $diagnoses)),
      ['prenatal_send_to_hc'],
      "guard: $criterion: $reason, enrolled in both programs: $case",
      $passed,
      $failed
    );

    assert_same(
      referral_activities(with_diagnoses(postpartum_visit($earlier_visits, $measurements + $enrolled_in_none), $diagnoses)),
      ['prenatal_send_to_hc'],
      "guard: $criterion: $reason, enrolled in neither program, expected once: $case",
      $passed,
      $failed
    );
  }
}

// The near misses of the same reasons, which do not call for a referral.
$no_reasons = [
  'specialist at the health center, no mental health diagnosis' => [
    [],
    ['prenatal_mental_health' => mental_health('1')],
  ],
  'not confident of the LMP, no reason given' => [
    [],
    ['last_menstrual_period' => lmp_not_confident(NULL)],
  ],
  'HIV diagnosed at the same visit, no HIV program at the health center' => [
    ['hiv'],
    ['prenatal_hiv_test' => hiv_test(['none'])],
  ],
  'HIV program at the health center, no HIV diagnosis' => [
    [],
    ['prenatal_hiv_test' => hiv_test(['hiv-program-hc'])],
  ],
  'hypertension diagnosed at the same visit only' => [
    ['gestational-hypertension-immediate'],
    [],
  ],
];
foreach ($no_reasons as $case => $visit) {
  $diagnoses = $visit[0];
  $measurements = $visit[1];
  assert_same(
    referral_expected(with_diagnoses(postpartum_visit([], $measurements), $diagnoses)),
    FALSE,
    "guard: $criterion: not expected: $case",
    $passed,
    $failed
  );
}

/**
 * Builds a list field of a node as Drupal loads it.
 *
 * An empty field loads as an empty array, without the language key.
 */
function stored_list(array $values) {
  if (empty($values)) {
    return [];
  }
  return [
    LANGUAGE_NONE => array_map(function ($value) {
      return ['value' => $value];
    }, $values),
  ];
}

/**
 * Returns the diagnoses the report derives from a stored diagnoses field.
 */
function derived_diagnoses(array $stored) {
  return array_values(array_diff($stored, ['none']));
}

/**
 * Builds the data of a stored visit, as the report assembles it.
 *
 * The encounter node holds the fields as stored, and the derived values are
 * taken from the same input, so that the two always agree.
 *
 * @param string $date
 *   The date of the visit.
 * @param array $diagnoses
 *   The stored diagnoses. ['none'] and [] both mean that there are none.
 * @param array $past_diagnoses
 *   The stored diagnoses reported from lab history, in the same form.
 * @param array $measurements
 *   The measurements of the visit, keyed by type.
 * @param string|null $type
 *   The stored encounter type. NULL for a visit stored without one, which
 *   counts as a nurse visit.
 */
function stored_visit($date, array $diagnoses, array $past_diagnoses = [], array $measurements = [], $type = 'nurse') {
  $encounter = new stdClass();
  $encounter->type = 'prenatal_encounter';
  $encounter->field_scheduled_date[LANGUAGE_NONE] = [
    ['value' => "$date 00:00:00", 'value2' => "$date 00:00:00"],
  ];
  $encounter->field_prenatal_encounter_type = stored_list(empty($type) ? [] : [$type]);
  $encounter->field_prenatal_diagnoses = stored_list($diagnoses);
  $encounter->field_past_prenatal_diagnoses = stored_list($past_diagnoses);

  return [
    'encounter' => $encounter,
    'encounter_type' => empty($type) ? 'nurse' : $type,
    'diagnoses' => derived_diagnoses($diagnoses),
    'past_diagnoses' => derived_diagnoses($past_diagnoses),
    'measurements_by_type' => nurse_measurements($measurements),
  ];
}

/**
 * Returns the activities of a visit after the postpartum rules were applied.
 *
 * Danger Signs and Family Planning stand for the activities that were expected
 * before. The list is sorted, since the order has no meaning in the report.
 *
 * @param array $visit
 *   The visit, built by stored_visit().
 * @param array $earlier_nurse_visits
 *   The earlier nurse visits, oldest first, built by stored_visit().
 * @param array $earlier_chw_visits
 *   The earlier CHW visits, oldest first, built by stored_visit().
 */
function activities_after_postpartum_rules(array $visit, array $earlier_nurse_visits, array $earlier_chw_visits = []) {
  $scheduled = $visit['encounter']->field_scheduled_date[LANGUAGE_NONE][0]['value2'];
  $diagnoses_so_far = [];
  foreach ($earlier_nurse_visits as $earlier_visit) {
    $diagnoses_so_far = array_merge($diagnoses_so_far, $earlier_visit['diagnoses'], $earlier_visit['past_diagnoses']);
  }
  $encounter_data = $visit + [
    'start_date_obj' => new DateTime(explode(' ', $scheduled)[0]),
    'previous_nurse_encounters_data' => $earlier_nurse_visits,
    'previous_chw_encounters_data' => $earlier_chw_visits,
    'lmp_date' => NULL,
    'diagnoses_so_far' => array_unique($diagnoses_so_far),
  ];

  $expected = ['danger_signs', 'prenatal_family_planning'];
  hedley_reports_prenatal_add_postpartum_unique_nurse_activities($encounter_data, $expected);
  sort($expected);
  return $expected;
}

// SPECIALITY CARE AT A NURSE'S POSTPARTUM VISIT
//
// The app shows Speciality Care at a nurse's postpartum visit when an earlier
// nurse visit of the pregnancy gives a reason to ask about the ARV or the NCD
// program. The report has to expect it for the same women, so that skipping
// it shows as missing.
//
// The whole list of activities is compared each time. That also shows that
// Speciality Care is expected once, and that the other activities are the same
// with and without it.
$activities_before = ['danger_signs', 'prenatal_family_planning'];
$without_speciality_care = [
  'danger_signs',
  'postpartum_treatment_review',
  'prenatal_breastfeeding',
  'prenatal_family_planning',
];
$with_speciality_care = array_merge($without_speciality_care, ['prenatal_speciality_care']);

$postpartum = stored_visit('2026-06-01', [], [], [], 'nurse-postpartum');
$known_positive = ['prenatal_hiv_test' => earlier_hiv_test('known-as-positive')];
$tested_today = ['prenatal_hiv_test' => earlier_hiv_test('run-today')];

$codes_by_reason = [
  'HIV' => ['hiv', 'hiv-recurrent'],
  'a partner with HIV' => ['partner-hiv', 'partner-hiv-recurrent'],
  'any hypertension' => [
    'chronic-hypertension-immediate',
    'chronic-hypertension-recheck',
    'gestational-hypertension-immediate',
    'gestational-hypertension-recheck',
  ],
  'preeclampsia' => [
    'moderate-preeclampsia-initial',
    'moderate-preeclampsia-initial-ega-37+',
    'moderate-preeclampsia-recurrent',
    'moderate-preeclampsia-recurrent-ega-37+',
    'severe-preeclampsia-initial',
    'severe-preeclampsia-initial-ega-37+',
    'severe-preeclampsia-recurrent',
    'severe-preeclampsia-recurrent-ega-37+',
  ],
  'eclampsia' => ['eclampsia'],
  'diabetes' => [
    'diabetes-initial',
    'diabetes',
    'gestational-diabetes-initial',
    'gestational-diabetes',
  ],
];

// Criterion 1.
foreach ($codes_by_reason as $reason => $codes) {
  $criterion = "Speciality Care is expected if an earlier nurse visit found $reason";
  foreach ($codes as $code) {
    assert_same(
      activities_after_postpartum_rules($postpartum, [
        stored_visit('2026-02-01', [$code]),
      ]),
      $with_speciality_care,
      "$criterion: $code",
      $passed,
      $failed
    );
  }
}

$criterion = 'Speciality Care is expected if any earlier nurse visit found one of the diagnoses';
$found_cases = [
  'listed after a diagnosis that is not a reason' => [
    stored_visit('2026-02-01', ['malaria', 'gestational-hypertension-immediate']),
  ],
  'the visit has no stored encounter type' => [
    stored_visit('2026-02-01', ['gestational-hypertension-immediate'], [], [], NULL),
  ],
  'found at an earlier postpartum visit' => [
    stored_visit('2026-02-01', []),
    stored_visit('2026-05-20', ['chronic-hypertension-recheck'], [], [], 'nurse-postpartum'),
  ],
  'found at a visit with an HIV test run that day' => [
    stored_visit('2026-02-01', ['gestational-diabetes'], [], $tested_today),
  ],
  'HIV and hypertension at one visit, expected once' => [
    stored_visit('2026-02-01', ['hiv', 'chronic-hypertension-immediate']),
  ],
  'a reason at each of three visits, expected once' => [
    stored_visit('2026-01-01', ['hiv']),
    stored_visit('2026-02-01', ['gestational-hypertension-immediate']),
    stored_visit('2026-03-01', [], ['diabetes']),
  ],
];
foreach ($found_cases as $case => $earlier_visits) {
  assert_same(
    activities_after_postpartum_rules($postpartum, $earlier_visits),
    $with_speciality_care,
    "$criterion: $case",
    $passed,
    $failed
  );
}

// Criterion 2. These are the diabetes values the lab history field can hold.
$criterion = 'Speciality Care is expected if diabetes was reported from lab history';
foreach (['diabetes', 'gestational-diabetes'] as $code) {
  $visit_diagnoses = [
    'nothing stored as diagnosed at the visit' => [],
    '"none" stored as diagnosed at the visit' => ['none'],
    'another diagnosis made at the visit' => ['malaria'],
  ];
  foreach ($visit_diagnoses as $case => $diagnoses) {
    assert_same(
      activities_after_postpartum_rules($postpartum, [
        stored_visit('2026-02-01', $diagnoses, [$code]),
      ]),
      $with_speciality_care,
      "$criterion: $code, $case",
      $passed,
      $failed
    );
  }
}

// A woman who knew of the HIV is not tested, so the visit makes no diagnosis.
// The visit is then stored either with no diagnoses at all, or with 'none'.
$criterion = 'Speciality Care is expected if the woman was known to be HIV positive';
assert_same(
  activities_after_postpartum_rules($postpartum, [
    stored_visit('2026-02-01', [], [], $known_positive),
  ]),
  $with_speciality_care,
  "$criterion: nothing stored as diagnosed at the visit",
  $passed,
  $failed
);
$known_positive_diagnoses = [
  '"none" stored as diagnosed at the visit' => ['none'],
  'another diagnosis made at the visit' => ['malaria'],
  'a detectable viral load found at the visit' => ['hiv-detectable-viral-load'],
];
foreach ($known_positive_diagnoses as $case => $diagnoses) {
  assert_same(
    activities_after_postpartum_rules($postpartum, [
      stored_visit('2026-02-01', $diagnoses, [], $known_positive),
    ]),
    $with_speciality_care,
    "guard: $criterion: $case",
    $passed,
    $failed
  );
}

// Criterion 3. The visit with the reason is placed first, between and last
// among visits without diagnoses, in both of the forms these are stored in.
$criterion = 'One such earlier visit is enough, even if other visits had no diagnosis';
$reason_visits = [
  'hypertension' => stored_visit('2026-02-01', ['gestational-hypertension-immediate']),
  'diabetes reported from lab history' => stored_visit('2026-02-01', [], ['diabetes']),
  'known as HIV positive' => stored_visit('2026-02-01', [], [], $known_positive),
];
foreach ($reason_visits as $reason => $reason_visit) {
  foreach (['nothing' => [], '"none"' => ['none']] as $stored => $diagnoses) {
    $before = stored_visit('2026-01-01', $diagnoses, $diagnoses, $tested_today);
    $after = stored_visit('2026-03-01', $diagnoses, $diagnoses, $tested_today);
    $orders = [
      'first' => [$reason_visit, $after],
      'between' => [$before, $reason_visit, $after],
      'last' => [$before, $reason_visit],
    ];
    foreach ($orders as $order => $earlier_visits) {
      assert_same(
        activities_after_postpartum_rules($postpartum, $earlier_visits),
        $with_speciality_care,
        "$criterion: $reason $order, the others stored with $stored",
        $passed,
        $failed
      );
    }
  }
}

// Criterion 4.
$criterion = 'Without any of these, Speciality Care is not expected';
$no_reason_cases = [
  'no earlier nurse visit' => [],
  'an earlier visit with nothing stored' => [stored_visit('2026-02-01', [])],
  'an earlier visit with "none" stored' => [
    stored_visit('2026-02-01', ['none'], ['none']),
  ],
  'two earlier visits without diagnoses' => [
    stored_visit('2026-02-01', []),
    stored_visit('2026-03-01', ['none'], ['none']),
  ],
];
foreach ($no_reason_cases as $case => $earlier_visits) {
  assert_same(
    activities_after_postpartum_rules($postpartum, $earlier_visits),
    $without_speciality_care,
    "guard: $criterion: $case",
    $passed,
    $failed
  );
}

// Every other value the diagnoses fields can hold. A detectable viral load is
// left out: it is found in women already known as HIV positive, and the
// criteria do not say what it means without that.
require_once dirname(dirname(__DIR__)) . '/hedley_prenatal/hedley_prenatal.features.field_base.inc';
$prenatal_fields = hedley_prenatal_field_default_field_bases();
$reason_codes = array_merge(...array_values($codes_by_reason));
$other_codes = array_diff(
  array_keys($prenatal_fields['field_prenatal_diagnoses']['settings']['allowed_values']),
  $reason_codes,
  ['hiv-detectable-viral-load-initial', 'hiv-detectable-viral-load']
);
foreach ($other_codes as $code) {
  assert_same(
    activities_after_postpartum_rules($postpartum, [
      stored_visit('2026-02-01', [$code]),
    ]),
    $without_speciality_care,
    "guard: $criterion: $code found",
    $passed,
    $failed
  );
}
$other_past_codes = array_diff(
  array_keys($prenatal_fields['field_past_prenatal_diagnoses']['settings']['allowed_values']),
  $reason_codes
);
foreach ($other_past_codes as $code) {
  assert_same(
    activities_after_postpartum_rules($postpartum, [
      stored_visit('2026-02-01', [], [$code]),
    ]),
    $without_speciality_care,
    "guard: $criterion: $code reported from lab history",
    $passed,
    $failed
  );
}

// Every note of the HIV test other than 'known-as-positive'.
$other_notes = array_diff(
  array_keys($prenatal_fields['field_test_execution_note']['settings']['allowed_values']),
  ['known-as-positive']
);
foreach ($other_notes as $note) {
  assert_same(
    activities_after_postpartum_rules($postpartum, [
      stored_visit('2026-02-01', ['malaria'], [], ['prenatal_hiv_test' => earlier_hiv_test($note)]),
    ]),
    $without_speciality_care,
    "guard: $criterion: the HIV test's note is $note",
    $passed,
    $failed
  );
}

// Only EARLIER visits held by a NURSE count.
assert_same(
  activities_after_postpartum_rules(
    stored_visit('2026-06-01', ['gestational-hypertension-immediate'], [], [], 'nurse-postpartum'),
    [stored_visit('2026-02-01', [])]
  ),
  $without_speciality_care,
  "guard: $criterion: hypertension found at this same visit only",
  $passed,
  $failed
);
assert_same(
  activities_after_postpartum_rules(
    $postpartum,
    [stored_visit('2026-02-01', [])],
    [
      stored_visit('2026-01-01', ['gestational-hypertension-immediate'], [], [], 'chw-1'),
    ]
  ),
  $without_speciality_care,
  "guard: $criterion: hypertension stored at a CHW visit only",
  $passed,
  $failed
);

// Criterion 5. Every reason, at a visit on the last day before the activity was
// introduced, on the day itself, and on the day after.
$launch_reasons = [
  'hypertension' => stored_visit('2022-05-01', ['gestational-hypertension-immediate']),
  'HIV' => stored_visit('2022-05-01', ['hiv']),
  'diabetes reported from lab history' => stored_visit('2022-05-01', [], ['diabetes']),
  'known as HIV positive' => stored_visit('2022-05-01', [], [], $known_positive),
];
foreach ($launch_reasons as $reason => $earlier_visit) {
  assert_same(
    activities_after_postpartum_rules(stored_visit('2022-09-24', [], [], [], 'nurse-postpartum'), [$earlier_visit]),
    $activities_before,
    "guard: Visits before 25 September 2022 do not expect Speciality Care: $reason, visit on 24 September",
    $passed,
    $failed
  );
  foreach (['2022-09-25', '2022-09-26'] as $date) {
    assert_same(
      activities_after_postpartum_rules(stored_visit($date, [], [], [], 'nurse-postpartum'), [$earlier_visit]),
      $with_speciality_care,
      "Visits from 25 September 2022 expect Speciality Care, also when the reason was found before that day: $reason, visit on $date",
      $passed,
      $failed
    );
  }
}

// Criterion 6. The comparisons above cover the postpartum visit's other
// activities. No other type of visit gets any of the postpartum ones.
foreach (['nurse', 'chw-1', 'chw-2', 'chw-3', 'chw-postpartum'] as $type) {
  assert_same(
    activities_after_postpartum_rules(
      stored_visit('2026-06-01', [], [], [], $type),
      [
        stored_visit('2026-02-01', ['hiv', 'gestational-hypertension-immediate'], ['diabetes'], $known_positive),
      ]
    ),
    $activities_before,
    "guard: Other activities of the report do not change: a $type visit",
    $passed,
    $failed
  );
}

report_results('Prenatal completion', $passed, $failed);

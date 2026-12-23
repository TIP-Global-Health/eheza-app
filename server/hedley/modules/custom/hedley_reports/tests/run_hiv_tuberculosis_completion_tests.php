<?php

/**
 * @file
 * Standalone tests of the HIV and Tuberculosis completion rules.
 *
 * Runs without Drupal bootstrap: hedley_reports.module is loaded directly.
 * A visit expects Diagnostics until an earlier visit has Diagnostics saved.
 * From then on, visits expect Symptom Review.
 */

define('LANGUAGE_NONE', 'und');

require_once dirname(__DIR__) . '/hedley_reports.module';
require_once __DIR__ . '/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * Builds an earlier visit's data, with the given measurement types saved.
 */
function visit(array $measurement_types = []) {
  $measurements_by_type = [];
  foreach ($measurement_types as $measurement_type) {
    $measurements_by_type[$measurement_type] = new stdClass();
  }
  return [
    'encounter' => new stdClass(),
    'measurements_by_type' => $measurements_by_type,
  ];
}

/**
 * Returns which of Diagnostics and Symptom Review a visit expects.
 */
function diagnostics_or_symptom_review($program, array $previous_visits, array $completed = []) {
  $function = "hedley_reports_{$program}_expected_main_activities";
  $candidates = ["{$program}_diagnostics", "{$program}_symptom_review"];
  return array_values(array_intersect($candidates, $function($previous_visits, $completed)));
}

foreach (['hiv' => 'HIV', 'tuberculosis' => 'Tuberculosis'] as $program => $label) {
  $diagnostics = "{$program}_diagnostics";
  $medication = "{$program}_medication";
  $symptom_review = "{$program}_symptom_review";

  $empty = visit();
  $diagnosed = visit([$diagnostics]);

  // Each case lists the earlier visits, and then what this visit has saved.
  // Visits with no Diagnostics saved at an earlier visit.
  $cases = [
    'the first visit' => [
      [],
      [],
    ],
    'the first visit, with its own Diagnostics saved,' => [
      [],
      [$diagnostics],
    ],
    'a visit after an empty one' => [
      [$empty],
      [],
    ],
    'a visit after several empty ones' => [
      [$empty, $empty],
      [],
    ],
    'a visit after one with only Medication' => [
      [visit([$medication])],
      [],
    ],
    'a visit after one with only Symptom Review' => [
      [visit([$symptom_review])],
      [],
    ],
    'a visit with its own Diagnostics saved, after an empty one,' => [
      [$empty],
      [$diagnostics],
    ],
    'a visit with its own Medication saved, after an empty one,' => [
      [$empty],
      [$medication],
    ],
  ];
  foreach ($cases as $case => $visits) {
    assert_same(diagnostics_or_symptom_review($program, $visits[0], $visits[1]), [$diagnostics], "$label: $case expects Diagnostics and not Symptom Review", $passed, $failed);
  }

  // Visits after one with Diagnostics saved.
  $cases = [
    'a visit after one with Diagnostics' => [
      [$diagnosed],
      [],
    ],
    'a visit after one with Diagnostics and Medication' => [
      [visit([$diagnostics, $medication])],
      [],
    ],
    'a visit after one with Diagnostics and then an empty one' => [
      [$diagnosed, $empty],
      [],
    ],
    'a visit after an empty one and then one with Diagnostics' => [
      [$empty, $diagnosed],
      [],
    ],
    'a visit with its own Diagnostics saved, after one with Diagnostics,' => [
      [$diagnosed],
      [$diagnostics],
    ],
  ];
  foreach ($cases as $case => $visits) {
    assert_same(diagnostics_or_symptom_review($program, $visits[0], $visits[1]), [$symptom_review], "$label: $case expects Symptom Review and not Diagnostics", $passed, $failed);
  }

  // Medication is expected at every visit.
  $function = "hedley_reports_{$program}_expected_main_activities";
  assert_same(in_array($medication, $function([$empty], [])), TRUE, "$label: a visit after an empty one expects Medication", $passed, $failed);
  assert_same(in_array($medication, $function([$diagnosed], [])), TRUE, "$label: a visit after one with Diagnostics expects Medication", $passed, $failed);
}

report_results('HIV and Tuberculosis completion', $passed, $failed);

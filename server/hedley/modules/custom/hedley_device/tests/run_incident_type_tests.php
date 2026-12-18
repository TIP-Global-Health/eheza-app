<?php

/**
 * @file
 * Standalone tests of the sync incident types the field offers.
 *
 * Every incident type the device sends must be one of the field's options,
 * or the admin edit form shows no type selected and cannot be saved as is.
 *
 * Run as: php run_incident_type_tests.php
 */

require_once dirname(__DIR__) . '/hedley_device.features.field_base.inc';
require_once dirname(dirname(__DIR__)) . '/hedley_reports/tests/assertions.inc';

$passed = 0;
$failed = 0;

$field_bases = hedley_device_field_default_field_bases();
$options = $field_bases['field_incident_type']['settings']['allowed_values'];

// The types the device sends, read from its sync encoder, e.g. "file-upload".
$encoder = file_get_contents(dirname(__DIR__, 6) . '/client/src/elm/SyncManager/Encoder.elm');
preg_match_all('/"incident_type", string "([^"]+)"/', $encoder, $matches);
$sent_types = $matches[1];

assert_same(count($sent_types) > 0, TRUE, 'the device encoder sends at least one incident type', $passed, $failed);

foreach ($sent_types as $type) {
  assert_same($options[$type] ?? NULL, 'Files upload', "an incident the device sends as \"$type\" is shown as \"Files upload\"", $passed, $failed);
}

// Content upload incidents are created by the backend, unchanged.
assert_same($options['content-upload'] ?? NULL, 'Content upload', 'content upload incidents keep their type', $passed, $failed);

assert_same(count($options), 2, 'the field offers two types', $passed, $failed);

report_results('Incident type', $passed, $failed);

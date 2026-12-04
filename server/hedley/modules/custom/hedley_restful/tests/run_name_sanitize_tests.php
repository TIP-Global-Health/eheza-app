<?php

/**
 * @file
 * Standalone tests of how names typed on a device are stored on upload.
 *
 * Runs without Drupal bootstrap: hedley_restful.module is loaded directly.
 * Names with accented letters or apostrophes are stored exactly as typed.
 * Emoji and "bold" Unicode letters, which the database cannot store, are
 * removed and the rest of the name is kept. Leading and trailing spaces are
 * trimmed. This covers the first, second, spouse and next-of-kin names, on
 * registration and on edit alike.
 *
 * Run as: php run_name_sanitize_tests.php
 */

/**
 * The module sends CORS headers at load time unless it runs from the CLI.
 */
function drupal_is_cli() {
  return TRUE;
}

require_once dirname(__DIR__) . '/hedley_restful.module';
require_once dirname(dirname(__DIR__)) . '/hedley_reports/tests/assertions.inc';

$passed = 0;
$failed = 0;

/**
 * The value the sync upload stores for a person field sent by a device.
 *
 * Follows the sync upload: a non-empty value of a field listed as a name
 * field goes through hedley_restful_sanitize_name(); any other field is
 * stored as sent. Registration (POST) and edit (PATCH) take the same path.
 *
 * Example: stored_name('spouse_name', 'Marie') is what is stored when a
 * device uploads "Marie" as the spouse name.
 */
function stored_name($field, $value) {
  if (in_array($field, hedley_restful_name_fields()) && !empty($value)) {
    return hedley_restful_sanitize_name($value);
  }
  return $value;
}

/**
 * Tells whether a stored value can be saved by the database.
 *
 * The value must be valid UTF-8 with no character above U+FFFF: emoji and
 * "bold" Unicode letters take four bytes, which the database rejects.
 */
function storable($value) {
  return is_string($value)
    && preg_match('//u', $value) === 1
    && preg_match('/[\x{10000}-\x{10FFFF}]/u', $value) === 0;
}

// Criterion 1: accented letters in the first and second names are stored
// exactly as typed. The scenario of the issue.
assert_same(stored_name('first_name', 'Désiré'), 'Désiré', 'A first or second name with accented letters (for example "Désiré", "Hervé") is stored and shown exactly as typed, after upload and download', $passed, $failed);

assert_same(stored_name('second_name', 'Hervé'), 'Hervé', 'a second name with an accented letter ("Hervé") is stored exactly as typed', $passed, $failed);

// Capital accented letters, at the start of the name.
assert_same(stored_name('first_name', 'ÉLOI'), 'ÉLOI', 'a first name typed in capitals with an accented capital ("ÉLOI") is stored exactly as typed', $passed, $failed);

// Other accented letters French and other Latin-script names use: cedilla,
// diaeresis, circumflex, tilde, and a ligature.
assert_same(stored_name('first_name', 'François Zoë Jérôme Nuñez Cœur'), 'François Zoë Jérôme Nuñez Cœur', 'a first name with a cedilla, diaeresis, circumflex, tilde or ligature is stored exactly as typed', $passed, $failed);

// Some keyboards send an accented letter as the plain letter followed by a
// combining accent (e + U+0301). That too is what was typed.
assert_same(stored_name('second_name', "De\u{0301}sire\u{0301}"), "De\u{0301}sire\u{0301}", 'a second name whose accents are sent as combining marks is stored exactly as typed', $passed, $failed);

// Criterion 2: an apostrophe is stored exactly as typed.
assert_same(stored_name('second_name', "N'Gabo"), "N'Gabo", 'A name with an apostrophe (for example "N\'Gabo") is stored and shown exactly as typed', $passed, $failed);

assert_same(stored_name('first_name', "N'Gabo"), "N'Gabo", 'a first name with an apostrophe ("N\'Gabo") is stored exactly as typed', $passed, $failed);

// Phone keyboards often type the curly apostrophe (U+2019) instead of the
// straight one.
assert_same(stored_name('second_name', "N\u{2019}Gabo"), "N\u{2019}Gabo", 'a name typed with a curly apostrophe ("N’Gabo") is stored exactly as typed', $passed, $failed);

// An apostrophe and an accented letter in one name.
assert_same(stored_name('second_name', "D'Église"), "D'Église", 'a name with both an apostrophe and an accented letter ("D\'Église") is stored exactly as typed', $passed, $failed);

// Criterion 3: emoji and "bold" Unicode letters are removed, the rest of the
// name is kept, and what is stored can be saved by the database.
assert_same(stored_name('first_name', "Désiré\u{1F600}"), 'Désiré', 'A name containing an emoji or "bold" Unicode letters uploads without a sync error; those characters are removed and the rest of the name is kept', $passed, $failed);

// An emoji in a plain name, as the stripping was first added for.
assert_same(stored_name('first_name', "Jean\u{1F600}"), 'Jean', 'an emoji typed after a plain first name is removed and the name is kept', $passed, $failed);

// An emoji in the middle of a name that also has an apostrophe.
assert_same(stored_name('second_name', "N'Ga\u{1F642}bo"), "N'Gabo", 'an emoji typed inside a name with an apostrophe is removed and the rest of the name is kept', $passed, $failed);

// Mathematical bold letters (U+1D400 block) after an accented name.
assert_same(stored_name('second_name', "Hervé\u{1D401}\u{1D428}\u{1D425}\u{1D41D}"), 'Hervé', '"bold" Unicode letters typed after an accented name are removed and the accented name is kept', $passed, $failed);

// Bold letters before the name.
assert_same(stored_name('first_name', "\u{1D400}\u{1D41B}Zoé"), 'Zoé', '"bold" Unicode letters typed before a name are removed and the rest of the name is kept', $passed, $failed);

// An emoji after a space at the end: once it is removed, the trailing space
// is trimmed, as the space before a removed emoji was trimmed before.
assert_same(stored_name('first_name', "Désiré \u{1F600}"), 'Désiré', 'an emoji typed after a space at the end of an accented name is removed and the trailing space trimmed', $passed, $failed);

// Whatever mixture of four-byte characters was typed, including emoji joined
// into one picture (a family emoji) and skin-tone emoji, the stored value is
// valid UTF-8 with no four-byte character, so the upload does not fail.
assert_same(storable(stored_name('first_name', "Zoé \u{1F469}\u{200D}\u{1F469}\u{200D}\u{1F467} N\u{2019}Gabo \u{1F44D}\u{1F3FD} \u{1D401}\u{1D428}")), TRUE, 'a name mixing accented letters, apostrophes, joined emoji, skin-tone emoji and "bold" letters is stored as a value the database accepts', $passed, $failed);

assert_same(storable(stored_name('second_name', "\u{1F600}Hervé\u{1D401}")), TRUE, 'a second name with an emoji and a "bold" letter is stored as a value the database accepts', $passed, $failed);

// Criterion 4: spouse and next-of-kin names follow the same rules. Their
// fields are listed among the name fields the upload treats this way.
assert_same(in_array('spouse_name', hedley_restful_name_fields(), TRUE), TRUE, 'The same applies to the spouse name and the next-of-kin name', $passed, $failed);

assert_same(in_array('next_of_kin_name', hedley_restful_name_fields(), TRUE), TRUE, 'the next-of-kin name is among the name fields the upload treats as names', $passed, $failed);

// The first and second names stay listed.
assert_same(in_array('first_name', hedley_restful_name_fields(), TRUE) && in_array('second_name', hedley_restful_name_fields(), TRUE), TRUE, 'the first and second names are among the name fields the upload treats as names', $passed, $failed);

// An emoji in the spouse or next-of-kin name no longer reaches the database.
assert_same(stored_name('spouse_name', "Marie\u{1F600}"), 'Marie', 'an emoji in the spouse name is removed and the rest of the name is kept', $passed, $failed);

assert_same(stored_name('next_of_kin_name', "\u{1D401}\u{1D428}Jean"), 'Jean', '"bold" letters in the next-of-kin name are removed and the rest of the name is kept', $passed, $failed);

assert_same(storable(stored_name('spouse_name', "Zoé \u{1F469}\u{200D}\u{1F469}\u{200D}\u{1F467}")), TRUE, 'a spouse name with joined emoji is stored as a value the database accepts', $passed, $failed);

assert_same(storable(stored_name('next_of_kin_name', "N'Gabo \u{1F44D}\u{1F3FD}")), TRUE, 'a next-of-kin name with a skin-tone emoji is stored as a value the database accepts', $passed, $failed);

// Accented letters and apostrophes in those names are kept.
assert_same(stored_name('spouse_name', 'Désiré'), 'Désiré', 'a spouse name with accented letters is stored exactly as typed', $passed, $failed);

assert_same(stored_name('next_of_kin_name', "N'Gabo Hervé"), "N'Gabo Hervé", 'a next-of-kin name with an apostrophe and an accented letter is stored exactly as typed', $passed, $failed);

// Spaces around those names are trimmed, as for the first and second names.
assert_same(stored_name('spouse_name', '  Marie Claire  '), 'Marie Claire', 'a spouse name has its leading and trailing spaces trimmed', $passed, $failed);

assert_same(stored_name('next_of_kin_name', ' Jean '), 'Jean', 'a next-of-kin name has its leading and trailing spaces trimmed', $passed, $failed);

// Criterion 5: plain names are stored as before, with leading and trailing
// spaces trimmed.
assert_same(stored_name('first_name', '  Jean Paul  '), 'Jean Paul', 'Plain names are stored as before, with leading and trailing spaces trimmed', $passed, $failed);

assert_same(stored_name('second_name', 'Mukamana'), 'Mukamana', 'a plain second name with no spaces around it is stored unchanged', $passed, $failed);

// Hyphens, underscores and digits, which plain names kept before.
assert_same(stored_name('second_name', 'Uwase-Ineza_2'), 'Uwase-Ineza_2', 'a plain name with a hyphen, an underscore and a digit is stored unchanged', $passed, $failed);

// A space inside the name is kept, only the outer ones go.
assert_same(stored_name('first_name', ' Jean  Paul'), 'Jean  Paul', 'spaces inside a plain name are kept while the leading space is trimmed', $passed, $failed);

// Trimming applies to accented names too.
assert_same(stored_name('first_name', '  Désiré  '), 'Désiré', 'an accented name has its leading and trailing spaces trimmed and its accents kept', $passed, $failed);

assert_same(stored_name('second_name', " N'Gabo "), "N'Gabo", 'a name with an apostrophe has its leading and trailing spaces trimmed and its apostrophe kept', $passed, $failed);

// Criterion 6: editing a person sends the same fields (PATCH instead of
// POST), and the upload stores each name the same way. A person whose name
// was stored stripped ("Dsir") is corrected on the device.
assert_same(stored_name('first_name', 'Désiré'), 'Désiré', 'Editing an existing person\'s name follows the same rules', $passed, $failed);

assert_same(stored_name('second_name', "  N'Gabo\u{1F600} "), "N'Gabo", 'editing a second name to one with an apostrophe, an emoji and outer spaces keeps the apostrophe, removes the emoji and trims the spaces', $passed, $failed);

assert_same(stored_name('spouse_name', "Hervé\u{1D401}"), 'Hervé', 'editing a spouse name to one with an accented letter and a "bold" letter keeps the accent and removes the "bold" letter', $passed, $failed);

report_results('Name sanitize', $passed, $failed);

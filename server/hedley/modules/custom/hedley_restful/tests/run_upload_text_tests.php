<?php

/**
 * @file
 * Standalone tests of how uploaded text that is not a name is stored.
 *
 * Runs without Drupal bootstrap: hedley_restful.module is loaded directly.
 * The database stores text as utf8, which cannot hold 4-byte characters such
 * as emoji or "bold" letters. In a field that is not a name, such as a phone
 * number, the HMIS number, an address or a free-text answer, only those
 * characters are removed and the rest is stored as uploaded. Names are
 * cleaned as before, and a name the cleaning would empty leaves the stored
 * name unchanged on edit.
 *
 * Run as: php run_upload_text_tests.php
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
 * The value the sync upload stores for a field that is not a name.
 *
 * Example: stored_text('0788123456') is what is stored when a device uploads
 * "0788123456" as a phone number.
 */
function stored_text($value) {
  return hedley_restful_sanitize_text($value);
}

/**
 * What the sync upload does with a non-empty name field.
 *
 * Returns the name to store, or FALSE when the upload leaves the field
 * unchanged (on edit the previous name stays; on registration it is unset).
 */
function stored_name($value) {
  return hedley_restful_upload_name($value);
}

/**
 * Tells whether a stored value can be saved by the database.
 *
 * Strings must be valid UTF-8 with no character above U+FFFF. Numbers and
 * NULL are always storable. An array is storable when every element is.
 */
function storable($value) {
  if (is_array($value)) {
    foreach ($value as $element) {
      if (!storable($element)) {
        return FALSE;
      }
    }
    return TRUE;
  }
  if (!is_string($value)) {
    return TRUE;
  }
  return preg_match('//u', $value) === 1
    && preg_match('/[\x{10000}-\x{10FFFF}]/u', $value) === 0;
}

// Criterion 1: a 4-byte character in any text field that is not a name
// leaves a value the database accepts, so the write, and with it the whole
// upload batch, does not fail. The examples of the issue: a phone number,
// the HMIS number, an address and a free-text answer.
assert_same(storable(stored_text("0788123456\u{1F600}")), TRUE, 'A record uploaded with an emoji or other 4-byte character in any text field is saved, the batch completes, and the device\'s later uploads go through', $passed, $failed);

// The HMIS number, with "bold" letters (U+1D400 block) typed into it.
assert_same(storable(stored_text("HMIS-\u{1D401}\u{1D41A}12")), TRUE, 'an HMIS number with "bold" letters is stored as a value the database accepts', $passed, $failed);

// An address part (village, cell), with an emoji between words.
assert_same(storable(stored_text("Kimironko \u{1F3E0} Gasabo")), TRUE, 'an address with an emoji is stored as a value the database accepts', $passed, $failed);

// A free-text answer mixing joined emoji (a family: three people joined by
// U+200D), a skin-tone emoji and "bold" letters.
assert_same(storable(stored_text("Mother says \u{1F469}\u{200D}\u{1F469}\u{200D}\u{1F467} ok \u{1F44D}\u{1F3FD} \u{1D401}\u{1D428}")), TRUE, 'a free-text answer with joined emoji, a skin-tone emoji and "bold" letters is stored as a value the database accepts', $passed, $failed);

// A value made only of emoji.
assert_same(storable(stored_text("\u{1F600}\u{1F600}")), TRUE, 'a text value made only of emoji is stored as a value the database accepts', $passed, $failed);

// A multi-value field (an array of strings) with an emoji in one element.
assert_same(storable(stored_text(['clean', "with emoji \u{1F600}"])), TRUE, 'a multi-value text field with an emoji in one element is stored as values the database accepts', $passed, $failed);

// Criterion 2: only the 4-byte characters are removed; the rest is stored as
// uploaded. The example of the issue.
assert_same(stored_text("0788123456\u{1F600}"), '0788123456', 'In those fields only the 4-byte characters are removed. Everything else is stored as uploaded: "0788123456😀" is stored as "0788123456"', $passed, $failed);

// The phone number stays a string: its leading zero is kept.
assert_same(stored_text("\u{1F4DE}0788123456"), '0788123456', 'an emoji typed before a phone number is removed and the number is kept as a string with its leading zero', $passed, $failed);

// An emoji between words: both spaces around it are kept, since only the
// emoji is removed.
assert_same(stored_text("Kimironko \u{1F3E0} Gasabo"), 'Kimironko  Gasabo', 'an emoji between two words of an address is removed and the spaces around it are kept', $passed, $failed);

// Unlike a name, a text field is not trimmed: the space before a removed
// emoji at the end stays.
assert_same(stored_text("Désiré \u{1F600}"), 'Désiré ', 'an emoji at the end of a text value is removed and the space before it is kept, not trimmed', $passed, $failed);

// Unlike a name, punctuation, accents and line breaks survive.
assert_same(stored_text("Pain: high!\n\u{1F622} Fièvre (3 jours)?"), "Pain: high!\n Fièvre (3 jours)?", 'an emoji in a multi-line free-text answer is removed and the punctuation, accents and line break are kept', $passed, $failed);

// "Bold" letters inside an HMIS number.
assert_same(stored_text("HMIS-\u{1D401}\u{1D41A}12"), 'HMIS-12', '"bold" letters inside an HMIS number are removed and the rest is kept', $passed, $failed);

// A skin-tone emoji is two 4-byte characters; both go.
assert_same(stored_text("ok \u{1F44D}\u{1F3FD}"), 'ok ', 'a skin-tone emoji in a text value is removed entirely', $passed, $failed);

// A 3-byte symbol (U+2764 with the variation selector U+FE0F) next to a
// 4-byte emoji: only the 4-byte emoji goes. The name cleaning would remove
// both; a text field keeps the 3-byte ones.
assert_same(stored_text("Thanks \u{2764}\u{FE0F}\u{1F600}"), "Thanks \u{2764}\u{FE0F}", 'next to a 4-byte emoji, 3-byte symbols such as a heart with its variation selector are kept', $passed, $failed);

// A value made only of 4-byte characters becomes an empty string.
assert_same(stored_text("\u{1F600}\u{1F600}"), '', 'a text value made only of emoji is stored as an empty string', $passed, $failed);

// Each element of a multi-value field is cleaned, in order, with its index.
$uploaded_list = ['clean', "with emoji \u{1F600}", "\u{1D400}b"];
assert_same(stored_text($uploaded_list), ['clean', 'with emoji ', 'b'], 'in a multi-value text field each element has only its 4-byte characters removed, and the elements keep their order', $passed, $failed);

// Criterion 3: text with no 4-byte characters is stored exactly as uploaded.
assert_same(stored_text('0788123456'), '0788123456', 'Text with no 4-byte characters is stored exactly as uploaded', $passed, $failed);

// Leading and trailing spaces, inner double spaces and tabs are not touched.
assert_same(stored_text("  Kimironko  \tGasabo  "), "  Kimironko  \tGasabo  ", 'spaces and tabs around and inside a text value are stored as uploaded', $passed, $failed);

// Punctuation, symbols and line breaks a free-text answer may carry.
assert_same(stored_text("+250 (788) 123-456 #7; <b>50%</b> & \"ok\"\r\nline 2"), "+250 (788) 123-456 #7; <b>50%</b> & \"ok\"\r\nline 2", 'punctuation, symbols, markup and line breaks are stored as uploaded', $passed, $failed);

// Accents, apostrophes (straight and curly), combining marks.
assert_same(stored_text("D'Église N\u{2019}Gabo De\u{0301}sire\u{0301}"), "D'Église N\u{2019}Gabo De\u{0301}sire\u{0301}", 'accents, apostrophes and combining marks in a text value are stored as uploaded', $passed, $failed);

// 3-byte characters the database can store: a heart with its variation
// selector, a keycap digit, the euro sign, CJK and Ethiopic letters, and a
// lone zero-width joiner. The name cleaning removes some of these; a text
// field keeps them all.
assert_same(stored_text("\u{2764}\u{FE0F} 1\u{FE0F}\u{20E3} € 中文 ሰላም a\u{200D}b"), "\u{2764}\u{FE0F} 1\u{FE0F}\u{20E3} € 中文 ሰላም a\u{200D}b", '3-byte symbols such as a heart, a keycap digit, the euro sign and non-Latin letters are stored as uploaded', $passed, $failed);

// A string the PHP empty() test treats as empty is still a value.
assert_same(stored_text('0'), '0', 'the text "0" is stored as uploaded', $passed, $failed);

assert_same(stored_text(''), '', 'an empty text value is stored as an empty string', $passed, $failed);

// The other shapes the upload passes through this path: numbers, NULL,
// booleans and arrays. Each is stored as uploaded, type included.
assert_same(stored_text(0), 0, 'the number 0 is stored as uploaded', $passed, $failed);

assert_same(stored_text(42), 42, 'a whole number is stored as uploaded', $passed, $failed);

assert_same(stored_text(36.6), 36.6, 'a decimal number is stored as uploaded', $passed, $failed);

assert_same(stored_text(NULL), NULL, 'a value uploaded as null is stored as null', $passed, $failed);

// Booleans (for example the "deleted" flag) reach the same path. They are
// outside the documented shapes, but must not turn into strings.
assert_same(stored_text(FALSE), FALSE, 'a value uploaded as false is stored as false', $passed, $failed);

assert_same(stored_text(TRUE), TRUE, 'a value uploaded as true is stored as true', $passed, $failed);

assert_same(stored_text([]), [], 'an empty multi-value field is stored as an empty array', $passed, $failed);

assert_same(stored_text(['fever', 'cough']), ['fever', 'cough'], 'a multi-value text field with no 4-byte characters is stored as uploaded', $passed, $failed);

assert_same(stored_text([1, 2.5, '03']), [1, 2.5, '03'], 'a multi-value field of numbers and numeric strings is stored as uploaded, types included', $passed, $failed);

// Criterion 4: names are cleaned as before. The example of the issue.
assert_same(stored_name("Désiré \u{1F600}"), 'Désiré', 'Names are cleaned as before: "Désiré 😀" is stored as "Désiré"', $passed, $failed);

assert_same(stored_name('  Jean Paul  '), 'Jean Paul', 'a plain name has its leading and trailing spaces trimmed', $passed, $failed);

assert_same(stored_name("N\u{2019}Gabo"), "N\u{2019}Gabo", 'a name with a curly apostrophe is stored as typed', $passed, $failed);

assert_same(stored_name("\u{1D400}\u{1D41B}Zoé"), 'Zoé', '"bold" letters before a name are removed and the rest of the name is kept', $passed, $failed);

// A single keepable letter next to an emoji is still a name, not "no answer".
assert_same(stored_name("A\u{1F600}"), 'A', 'a one-letter name followed by an emoji is stored as that letter', $passed, $failed);

// A name made of digits only is kept: digits are characters a name keeps.
assert_same(stored_name('2'), '2', 'a name made only of a digit is stored as typed', $passed, $failed);

// Criterion 5: a name made only of characters the name cleaning removes
// leaves the field unchanged, so an edit keeps the previous name. The
// example of the issue.
assert_same(stored_name("\u{1F600}"), FALSE, 'Editing a person to a name made only of characters that can\'t be kept, such as "😀", leaves the person\'s previous name on the server', $passed, $failed);

// "Bold" letters only, the other example in the issue body.
assert_same(stored_name("\u{1D400}\u{1D427}\u{1D427}\u{1D41A}"), FALSE, 'editing a name to "bold" letters only leaves the previous name', $passed, $failed);

// Several emoji with spaces around and between them: the spaces are trimmed
// too, so nothing is left.
assert_same(stored_name("  \u{1F600} \u{1F600}  "), FALSE, 'editing a name to emoji separated by spaces leaves the previous name', $passed, $failed);

// A joined family emoji: its zero-width joiners are not kept in a name
// either.
assert_same(stored_name("\u{1F469}\u{200D}\u{1F469}\u{200D}\u{1F467}"), FALSE, 'editing a name to a joined emoji leaves the previous name', $passed, $failed);

// A 3-byte heart with its variation selector: storable in the database, but
// the name cleaning removes it, so it too leaves nothing to keep.
assert_same(stored_name("\u{2764}\u{FE0F}"), FALSE, 'editing a name to a 3-byte symbol the name cleaning removes leaves the previous name', $passed, $failed);

// Punctuation only: the issue body defines these as characters the name
// cleaning removes.
assert_same(stored_name('!?.'), FALSE, 'editing a name to punctuation only leaves the previous name', $passed, $failed);

// Criterion 6: on registration the same value reaches the seam. Not setting
// the field and setting it empty both create the person with that name
// empty; what must not happen is storing the emoji or a non-empty leftover.
$registration_name = stored_name("\u{1F600}");
assert_same($registration_name === FALSE || $registration_name === '', TRUE, 'A new person whose name is made only of such characters is still created, with that name empty', $passed, $failed);

$registration_bold_name = stored_name("\u{1D400}\u{1D427}");
assert_same($registration_bold_name === FALSE || $registration_bold_name === '', TRUE, 'a new person whose name is made only of "bold" letters gets that name empty', $passed, $failed);

report_results('Upload text', $passed, $failed);

<?php

/**
 * @file
 * Standalone tests of which photo measurement sets the person's photo.
 *
 * Runs without Drupal bootstrap: hedley_restful.module is loaded directly.
 * A photo taken at a group session, Nutrition, Well Child or Family Nutrition
 * visit becomes the person's photo only when no photo of that person was
 * taken on a later date. Among photos of the same date, the one uploaded
 * last (the highest nid) wins. Deleted measurements, and measurements saved
 * without an image, never set the person's photo.
 *
 * Deleting the measurement whose photo is the person's photo makes the newest
 * remaining live photo the person's photo, or clears it when none remains.
 *
 * Run as: php run_person_photo_tests.php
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
 * Builds a photo measurement in the shape the seam takes.
 *
 * Example: photo(120, '2026-05-10') is an image taken on 10 May 2026, the
 * 120th node uploaded; options override 'deleted' and 'has_photo'.
 */
function photo($nid, $date, array $options = []) {
  return $options + [
    'nid' => $nid,
    'date' => $date,
    'deleted' => FALSE,
    'has_photo' => TRUE,
  ];
}

/**
 * Tells whether the measurement's photo becomes the person's photo.
 */
function becomes_person_photo(array $measurement, array $others) {
  return hedley_restful_photo_becomes_person_photo($measurement, $others);
}

// Criterion 1: a photo becomes the person's photo when no photo of that
// person was taken on a later date.
assert_same(becomes_person_photo(photo(300, '2026-05-10'), [
  photo(100, '2026-03-10'),
  photo(200, '2026-04-10'),
]), TRUE, 'A photo taken at a visit becomes the person\'s photo when no photo of that person was taken on a later date', $passed, $failed);

// The person's first photo ever: nothing else to compare with.
assert_same(becomes_person_photo(photo(100, '2026-05-10'), []), TRUE, 'the person\'s first visit photo becomes the person\'s photo', $passed, $failed);

// A late upload of the newest photo: other photos were uploaded after it
// (higher nids), but all were taken on earlier dates.
assert_same(becomes_person_photo(photo(100, '2026-05-10'), [
  photo(200, '2026-03-10'),
  photo(300, '2026-04-10'),
]), TRUE, 'a photo uploaded before older-dated photos still becomes the person\'s photo when it is the newest by date', $passed, $failed);

// Dates compared across a year boundary.
assert_same(becomes_person_photo(photo(100, '2026-01-01'), [
  photo(200, '2025-12-31'),
]), TRUE, 'a photo taken on 1 Jan becomes the person\'s photo over one taken on 31 Dec of the year before', $passed, $failed);

// A later-dated photo measurement that was deleted is no longer a photo of
// the person, so it does not hold back an earlier one.
assert_same(becomes_person_photo(photo(100, '2026-04-10'), [
  photo(200, '2026-05-10', ['deleted' => TRUE]),
]), TRUE, 'a deleted photo measurement taken on a later date does not stop a photo becoming the person\'s photo', $passed, $failed);

// A later-dated measurement saved without an image holds no photo, so no
// photo was taken on a later date.
assert_same(becomes_person_photo(photo(100, '2026-04-10'), [
  photo(200, '2026-05-10', ['has_photo' => FALSE]),
]), TRUE, 'a photo measurement without an image taken on a later date does not stop a photo becoming the person\'s photo', $passed, $failed);

// Criterion 2: an earlier-dated photo uploaded late does not replace the
// person's newer photo.
assert_same(becomes_person_photo(photo(200, '2026-04-10'), [
  photo(100, '2026-05-10'),
]), FALSE, 'A photo taken on an earlier date than the person\'s newest visit photo does not replace the person\'s photo, even when it is uploaded later', $passed, $failed);

// The newest photo is one of several others, not the last in the list.
assert_same(becomes_person_photo(photo(400, '2026-04-10'), [
  photo(100, '2026-06-10'),
  photo(200, '2026-03-10'),
  photo(300, '2026-02-10'),
]), FALSE, 'a late-uploaded photo does not replace the person\'s photo when any other photo was taken on a later date', $passed, $failed);

// The later photo is one day later only.
assert_same(becomes_person_photo(photo(200, '2026-05-09'), [
  photo(100, '2026-05-10'),
]), FALSE, 'a late-uploaded photo taken one day before the person\'s newest photo does not replace it', $passed, $failed);

// A deleted newest photo does not count, but a live one dated later still
// does.
assert_same(becomes_person_photo(photo(400, '2026-04-10'), [
  photo(100, '2026-06-10', ['deleted' => TRUE]),
  photo(200, '2026-05-10'),
]), FALSE, 'a late-uploaded photo does not replace the person\'s photo when a live photo was taken on a later date, besides a deleted one', $passed, $failed);

// Criterion 3: editing an older visit's photo measurement. The edited
// measurement keeps its nid, which is lower than the newer photo's.
assert_same(becomes_person_photo(photo(100, '2026-04-10'), [
  photo(200, '2026-05-10'),
]), FALSE, 'Editing an older visit\'s photo measurement does not change the person\'s photo', $passed, $failed);

// Editing the newest photo measurement still sets the person's photo.
assert_same(becomes_person_photo(photo(200, '2026-05-10'), [
  photo(100, '2026-04-10'),
]), TRUE, 'editing the person\'s newest visit photo measurement sets the person\'s photo', $passed, $failed);

// Criterion 4: a deleted measurement never sets the person's photo.
assert_same(becomes_person_photo(photo(100, '2026-04-10', ['deleted' => TRUE]), [
  photo(200, '2026-05-10'),
]), FALSE, 'Deleting a photo measurement never makes its photo the person\'s photo', $passed, $failed);

// Not even when it is the person's newest photo.
assert_same(becomes_person_photo(photo(200, '2026-05-10', ['deleted' => TRUE]), [
  photo(100, '2026-04-10'),
]), FALSE, 'deleting the person\'s newest photo measurement does not make its photo the person\'s photo', $passed, $failed);

// Nor when it is the person's only photo.
assert_same(becomes_person_photo(photo(100, '2026-05-10', ['deleted' => TRUE]), []), FALSE, 'deleting the person\'s only photo measurement does not make its photo the person\'s photo', $passed, $failed);

// Nor when it shares the newest date and was uploaded last.
assert_same(becomes_person_photo(photo(200, '2026-05-10', ['deleted' => TRUE]), [
  photo(100, '2026-05-10'),
]), FALSE, 'deleting a photo measurement uploaded last on the newest date does not make its photo the person\'s photo', $passed, $failed);

// Criterion 5: two photos taken on the same date. The one uploaded last
// (the higher nid) becomes the person's photo.
assert_same(becomes_person_photo(photo(200, '2026-05-10'), [
  photo(100, '2026-05-10'),
]), TRUE, 'When two photos were taken on the same date, the one uploaded last becomes the person\'s photo', $passed, $failed);

// The one uploaded first, saved again (edited), does not.
assert_same(becomes_person_photo(photo(100, '2026-05-10'), [
  photo(200, '2026-05-10'),
]), FALSE, 'when two photos were taken on the same date, editing the one uploaded first does not make it the person\'s photo', $passed, $failed);

// Uploaded last on the newest date, with older-dated photos uploaded after.
assert_same(becomes_person_photo(photo(200, '2026-05-10'), [
  photo(100, '2026-05-10'),
  photo(300, '2026-04-10'),
]), TRUE, 'the photo uploaded last on the newest date becomes the person\'s photo, though older-dated photos were uploaded after it', $passed, $failed);

// A same-date photo uploaded later but deleted does not win.
assert_same(becomes_person_photo(photo(100, '2026-05-10'), [
  photo(200, '2026-05-10', ['deleted' => TRUE]),
]), TRUE, 'when the same-date photo uploaded later was deleted, the remaining one becomes the person\'s photo', $passed, $failed);

// A same-date measurement uploaded later but saved without an image does
// not win either.
assert_same(becomes_person_photo(photo(100, '2026-05-10'), [
  photo(200, '2026-05-10', ['has_photo' => FALSE]),
]), TRUE, 'when the same-date measurement uploaded later has no image, the photo becomes the person\'s photo', $passed, $failed);

// Criterion 6: a measurement saved without an image never sets (or clears)
// the person's photo.
assert_same(becomes_person_photo(photo(200, '2026-05-10', ['has_photo' => FALSE]), [
  photo(100, '2026-04-10'),
]), FALSE, 'A photo measurement saved without an image does not clear or change the person\'s photo, as before', $passed, $failed);

assert_same(becomes_person_photo(photo(100, '2026-05-10', ['has_photo' => FALSE]), []), FALSE, 'the person\'s only photo measurement, saved without an image, does not set the person\'s photo', $passed, $failed);

assert_same(becomes_person_photo(photo(100, '2026-05-10', ['has_photo' => FALSE, 'deleted' => TRUE]), []), FALSE, 'a deleted photo measurement without an image does not set the person\'s photo', $passed, $failed);

/**
 * Builds a photo measurement that carries a file ID.
 *
 * Example: photo_file(200, '2026-05-10', 20) is the 200th node uploaded, an
 * image taken on 10 May 2026 stored as file 20. A NULL file ID means the
 * measurement was saved without an image.
 */
function photo_file($nid, $date, $fid, array $options = []) {
  return photo($nid, $date, $options + [
    'fid' => $fid,
    'has_photo' => $fid !== NULL,
  ]);
}

/**
 * Builds a photo measurement that has just been deleted.
 */
function deleted_photo_file($nid, $date, $fid) {
  return photo_file($nid, $date, $fid, ['deleted' => TRUE]);
}

/**
 * Tells what the person's photo becomes after a photo measurement is deleted.
 *
 * FALSE leaves it unchanged, NULL clears it, a file ID replaces it.
 */
function person_photo_after_delete($person_fid, array $deleted, array $others) {
  return hedley_restful_person_photo_after_delete($person_fid, $deleted, $others);
}

// In the deletion tests below, measurement nid N stores its image as file
// N / 10 (nid 200 holds file 20), and file 999 is a photo set on the person
// form, which no photo measurement references.
//
// Criterion 1: deleting the measurement whose photo is the person's photo
// makes the newest remaining live photo measurement's photo the person's
// photo. The scenario of the issue: photos at two visits, the newer deleted.
assert_same(person_photo_after_delete(20, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-04-10', 10),
]), 10, 'When a photo measurement whose photo is the person\'s photo is deleted, the person\'s photo becomes the newest of their remaining photo measurements that have a photo and are not deleted', $passed, $failed);

// Several remain; the newest by date is neither first nor last in the list,
// and was not uploaded last.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(300, '2026-03-10', 30),
  photo_file(200, '2026-05-10', 20),
  photo_file(400, '2026-04-10', 40),
]), 20, 'after deleting the person\'s photo measurement, the remaining photo taken on the latest date becomes the person\'s photo, though others were uploaded after it', $passed, $failed);

// Remaining measurements dated later than the chosen one are themselves
// deleted, or were saved without an image: they are skipped.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(100, '2026-03-10', 10),
  photo_file(300, '2026-05-10', 30, ['deleted' => TRUE]),
  photo_file(400, '2026-05-20', NULL),
]), 10, 'after deleting the person\'s photo measurement, remaining measurements that are deleted or have no image are passed over for the person\'s photo', $passed, $failed);

// The deleted measurement was the person's photo although it was not the
// newest (e.g. the newer photo arrived when the person's photo could not be
// updated). The newest remaining photo is chosen all the same.
assert_same(person_photo_after_delete(10, deleted_photo_file(100, '2026-04-10', 10), [
  photo_file(200, '2026-05-10', 20),
  photo_file(300, '2026-03-10', 30),
]), 20, 'after deleting an older photo measurement whose photo is the person\'s photo, the newest remaining photo becomes the person\'s photo', $passed, $failed);

// The only remaining live photo was taken on the same date as the deleted
// one, and uploaded before it.
assert_same(person_photo_after_delete(20, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-05-10', 10),
]), 10, 'after deleting the person\'s photo measurement, a remaining photo taken on the same date becomes the person\'s photo', $passed, $failed);

// Criterion 2: newest means the latest date taken; on the same date, the one
// uploaded last (the highest nid).
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(300, '2026-05-10', 30),
  photo_file(200, '2026-05-10', 20),
  photo_file(400, '2026-04-10', 40),
]), 30, 'Newest means the latest date taken; on the same date, the one uploaded last', $passed, $failed);

// Same date, listed with the one uploaded last first.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(200, '2026-05-10', 20),
  photo_file(300, '2026-05-10', 30),
]), 30, 'of two remaining photos taken on the same date, the one uploaded last becomes the person\'s photo, whatever their order', $passed, $failed);

// The latest date wins over the highest nid.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(100, '2026-05-10', 10),
  photo_file(400, '2026-04-10', 40),
]), 10, 'a remaining photo taken on a later date becomes the person\'s photo over one uploaded later but taken earlier', $passed, $failed);

// On the same date, the one uploaded last was deleted too: the other wins.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(200, '2026-05-10', 20),
  photo_file(300, '2026-05-10', 30, ['deleted' => TRUE]),
]), 20, 'when the remaining same-date photo uploaded last is deleted too, the other becomes the person\'s photo', $passed, $failed);

// On the same date, the one uploaded last has no image: the other wins.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-06-10', 50), [
  photo_file(200, '2026-05-10', 20),
  photo_file(300, '2026-05-10', NULL),
]), 20, 'when the remaining same-date measurement uploaded last has no image, the other becomes the person\'s photo', $passed, $failed);

// Dates compared across a year boundary.
assert_same(person_photo_after_delete(50, deleted_photo_file(500, '2026-02-10', 50), [
  photo_file(300, '2025-12-31', 30),
  photo_file(200, '2026-01-01', 20),
]), 20, 'after deleting the person\'s photo measurement, a photo taken on 1 Jan becomes the person\'s photo over one taken on 31 Dec of the year before', $passed, $failed);

// Criterion 3: nothing usable remains, so the person is left with no photo
// (NULL, which clears it, as opposed to FALSE, which keeps the deleted one).
assert_same(person_photo_after_delete(10, deleted_photo_file(100, '2026-05-10', 10), []), NULL, 'When no such photo measurement remains, the person is left with no photo', $passed, $failed);

assert_same(person_photo_after_delete(30, deleted_photo_file(300, '2026-05-10', 30), [
  photo_file(100, '2026-03-10', 10, ['deleted' => TRUE]),
  photo_file(200, '2026-04-10', 20, ['deleted' => TRUE]),
]), NULL, 'when every remaining photo measurement is deleted too, the person is left with no photo', $passed, $failed);

assert_same(person_photo_after_delete(30, deleted_photo_file(300, '2026-05-10', 30), [
  photo_file(100, '2026-03-10', NULL),
  photo_file(200, '2026-06-10', NULL),
]), NULL, 'when every remaining photo measurement has no image, the person is left with no photo', $passed, $failed);

assert_same(person_photo_after_delete(30, deleted_photo_file(300, '2026-05-10', 30), [
  photo_file(100, '2026-03-10', 10, ['deleted' => TRUE]),
  photo_file(200, '2026-06-10', NULL),
]), NULL, 'when the remaining photo measurements are deleted or have no image, the person is left with no photo', $passed, $failed);

// Criterion 4: the deleted measurement's photo is not the person's photo.
// Here an older photo is deleted while the person's photo is the newer one.
assert_same(person_photo_after_delete(20, deleted_photo_file(100, '2026-04-10', 10), [
  photo_file(200, '2026-05-10', 20),
]), FALSE, 'Deleting a photo measurement whose photo is not the person\'s photo leaves the person\'s photo unchanged', $passed, $failed);

// The deleted measurement is the newest by date, yet its photo is not the
// person's photo: which file the person shows decides, not the dates.
assert_same(person_photo_after_delete(10, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'deleting the newest photo measurement leaves the person\'s photo unchanged when its photo is not the person\'s photo', $passed, $failed);

// The deleted measurement was saved without an image.
assert_same(person_photo_after_delete(10, deleted_photo_file(200, '2026-05-10', NULL), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'deleting a photo measurement without an image leaves the person\'s photo unchanged', $passed, $failed);

// The person has no photo, and the deleted measurement has one: it was not
// the person's photo, so the person does not gain a photo either.
assert_same(person_photo_after_delete(NULL, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'deleting a photo measurement of a person with no photo leaves the person with no photo unchanged', $passed, $failed);

// Neither the person nor the deleted measurement has a photo. A missing
// photo on both sides does not make the deleted measurement's photo the
// person's photo.
assert_same(person_photo_after_delete(NULL, deleted_photo_file(200, '2026-05-10', NULL), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'deleting a photo measurement without an image, of a person with no photo, leaves the person\'s photo unchanged', $passed, $failed);

// Criterion 5: a photo set on the person form (file 999, referenced by no
// photo measurement) stays, even when the newest measurement is deleted.
assert_same(person_photo_after_delete(999, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'A photo set on the person form is never replaced or cleared by deleting a photo measurement', $passed, $failed);

// Not cleared when the deleted measurement was the person's only one.
assert_same(person_photo_after_delete(999, deleted_photo_file(200, '2026-05-10', 20), []), FALSE, 'a photo set on the person form is not cleared when the person\'s only photo measurement is deleted', $passed, $failed);

// Not replaced when the deleted measurement had no image.
assert_same(person_photo_after_delete(999, deleted_photo_file(200, '2026-05-10', NULL), [
  photo_file(100, '2026-04-10', 10),
]), FALSE, 'a photo set on the person form is not replaced when a photo measurement without an image is deleted', $passed, $failed);

// Criterion 6, in the shape the nightly duplicate clean-up leaves: one photo
// recorded twice at one visit (same date), one copy deleted. How the
// deletion arrives is outside this function; the data it sees is the same.
// The copy uploaded last held the person's photo and is deleted.
assert_same(person_photo_after_delete(20, deleted_photo_file(200, '2026-05-10', 20), [
  photo_file(100, '2026-05-10', 10),
  photo_file(50, '2026-03-10', 5),
]), 10, 'This holds whether the measurement is deleted from a device or by the nightly duplicate clean-up', $passed, $failed);

// The clean-up deletes the copy uploaded first, whose photo is not the
// person's photo.
assert_same(person_photo_after_delete(20, deleted_photo_file(100, '2026-05-10', 10), [
  photo_file(200, '2026-05-10', 20),
]), FALSE, 'when the duplicate clean-up deletes the copy uploaded first, the person\'s photo is unchanged', $passed, $failed);

report_results('Person photo', $passed, $failed);

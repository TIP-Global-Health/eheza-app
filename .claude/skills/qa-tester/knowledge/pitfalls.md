# QA Pitfalls — E-Heza

Mistakes made (or nearly made) during QA runs: symptom → wrong conclusion → rule. Read all
of them before every run; add new ones only at the end of a run. Pitfalls that belong only
to driving through the Chrome extension are in `chrome-extension.md`.

## Testing a stale build

- **Symptom:** the change is invisible in the app although the diff clearly adds it.
- **Wrong conclusion:** the feature is broken.
- **Rule:** check, in order: (1) the main tree is on the PR's branch — gulp serves only that
  tree; (2) gulp has finished compiling; (3) the build in the browser doing the run leaves
  nothing out: `git diff --quiet <version> -- client/src`. Each browser profile caches its
  own build. Comparing the version with HEAD raises false alarms — bookkeeping commits move
  HEAD without touching the client.

## A PR's commit list can contain work a later commit undoes

- **Symptom:** the plan is built from commit messages, and the behaviour is not in the app.
- **Wrong conclusion:** the feature is broken, or the build is stale.
- **Rule:** commit subjects describe intent at the time, not the merged result. Check the
  merged tree for the identifier a commit introduced (`git grep <symbol> <commit> -- client/src`).
  A late "Leave X where it is" or "Take out …" is usually a revert. Plan against the code.

## Screen unreachable

- **Symptom:** a menu item or activity the diff touches does not appear anywhere.
- **Wrong conclusion:** navigation is broken.
- **Rule:** check whether it is behind a feature flag or limited to a role (nurse, CHW, lab
  technician — see app-map) before calling it unreachable.

## Concluding from the backend too early

- **Symptom:** a node the UI should have created is missing in Drupal, or a saved edit sits
  in `shardChanges` forever.
- **Wrong conclusion:** sync, the encoder or the backend handler is broken.
- **Rule:** backend effects land only after an upload round, and two gates stand before it:
  the health centre's START SYNCING, and the upload lane's idle time (app-map). Run
  `h.common.syncAndWait(page)`, then query.

## Reading the wrong IndexedDB store

- **Symptom:** after a successful health-centre sync, `nodes` holds no persons.
- **Wrong conclusion:** the authority sync downloaded nothing.
- **Rule:** `nodes` holds general data only. Persons, relationships and measurements are in
  `shards`; count there.

## Stale device with a poisoned upload queue

- **Symptom:** the Error log repeats `Could not find UUID: <uuid>`; nothing uploads or
  downloads; the last successful contact is old.
- **Wrong conclusion:** the backend or the PR broke sync.
- **Rule:** after a server reinstall, a device's queued uploads point at UUIDs that no longer
  exist and the upload lane jams for good. Treat "the server was reinstalled" as an order to
  start the driver with `--fresh`, not as something to discover through sync errors.

## The loading screen is the pairing screen, and it can last 20 seconds

- **Symptom:** after a reload the app shows "This device has not yet been authorized…" with
  a pairing-code field.
- **Wrong conclusion:** the pairing was lost; mint a new code and pair again.
- **Rule:** that is what the app renders while it restores itself from IndexedDB, for up to
  15–20 s. Wait and read the state again. A code spent on this is wasted.

## Calling a slow load a known bug, and writing off a plan row

- **Symptom:** a section shows "The server indicated the following error: Not Found" through
  several reloads, and it matches a defect already in memory.
- **Wrong conclusion:** it is that defect; report the row BLOCKED. It loaded on a later
  reload and the row passed.
- **Rule:** a matching memory raises the prior; it does not close the question. Before
  calling a row blocked, reload several times over a minute or more. Data present in
  `shards` proves the app can show it. Report "not reproducing yet", not a bug's name.

## Planning a Case Management scenario without reading the pane's clearing rule

- **Symptom:** the follow-up entry the scenario needs vanishes the moment the encounter is
  created.
- **Wrong conclusion:** the follow-up was lost, sync ate it, or the PR removed the entry.
- **Rule:** each pane decides for itself whether an encounter clears its entry. Read the
  pane's rule and the table in app-map before choosing a pane.

## Picking one of several repeated blocks by walking up from a button

- **Symptom:** "the START SYNCING button of Nyange" picked by an ancestor containing "Nyange"
  clicked Muhondo's button.
- **Wrong conclusion:** the selector did not match. It matched too well: a common ancestor
  holds every block's text.
- **Rule:** scope to the container holding exactly one block —
  `page.locator('.health-center', { has: page.locator('h2', { hasText: 'Nyange' }) })` — and
  confirm afterwards which one changed.

## Judging a new UI element by its text instead of looking at it

- **Symptom:** a new dialog was signed off because its text and behaviour were right; the
  user then saw its button sticking 16 px out of the modal.
- **Wrong conclusion:** "the dialog was verified". Its content and behaviour were; its
  appearance never was.
- **Rule:** when a PR adds new UI, open the nearest existing sibling and compare geometry,
  not just text — `getBoundingClientRect()` on the element and its container. In E-Heza
  modals, a `fluid` button placed directly in `div.actions` always overhangs (Semantic's
  `.ui.modal .actions > .button` margin); correct dialogs wrap it in `div.two.ui.buttons`.

## Asserting on a marker the app never renders

- **Symptom:** a "nothing is selected" check passes on the fixed build and on the broken one.
- **Wrong conclusion:** the behaviour is verified.
- **Rule:** before trusting an absence, prove the marker ever appears. Yes/no inputs mark the
  chosen side on the `input` (`checked`), never on the `label`, so `label.active` is always
  absent. Read the Elm view to decide what to assert on.

## Building a fixture by hand when a helper can build it

- **Symptom:** the run spends its budget on registration and a dozen activities before it
  reaches the one screen under test.
- **Wrong conclusion:** manual QA is not worth it for this change.
- **Rule:** setup is a chain of e2e helpers in one driver command; the fixture is still made
  through the real UI. Spend the care on the screen under test. Never leave files in
  `client/e2e/` — anything there joins a CI job.

## Restarting the driver loses what was typed

- **Symptom:** after `qa.sh stop` / `start`, a form that had answers shows them empty.
- **Wrong conclusion:** the app dropped the input.
- **Rule:** a restart reloads the page; only what was saved survives. Read the state before
  carrying on, and restart only between steps that end in a Save.

## Cutting the top off a reply hides a failed command

- **Symptom:** a command's reply, piped through `sed -n '/"state"/,$p'` or `head` to keep it
  short, showed a plausible screen; the next step then found the page was not where it was
  meant to be.
- **Wrong conclusion:** the click ran and the app did something else.
- **Rule:** `"ok"` and `"error"` are the first lines of every reply. Never filter them out;
  trim only the end. A range such as `/"log"/,$p` prints nothing when the run logged nothing,
  and the checks go with it: save the reply to a file and print `ok`, `error`, `value` and `checks`.

## Planning several rows on one fixture without checking how they interact

- **Symptom:** the plan reused one acute illness encounter for a malaria row and a COVID
  row. After the malaria result was changed to Positive, the COVID test was gone.
- **Wrong conclusion:** the PR removed the COVID test.
- **Rule:** a row changes the record the next row starts from. While planning, read the
  conditions that show each row's screen (`expect…Task` in the module's `Utils.elm`)
  against the state the earlier rows leave, and order the rows, or split fixtures, to suit.

## Staged files ride along with the next commit

- **Symptom:** `git checkout <ref> -- <files>` put a PR's files in the main tree — and in
  the index.
- **Wrong conclusion:** working-tree changes stay local until someone commits them.
- **Rule:** a plain `git commit` by any session takes everything staged. After any
  checkout of paths, `git reset -q -- <files>` before the turn ends.

## Backdating a visit leaves its measurements dated today

- **Symptom:** after `h.common.backdateEncounter` and a sync, a form at the next visit says
  "No previous measurement on record", although the earlier visit holds a value.
- **Wrong conclusion:** the PR broke the previous-value lookup.
- **Rule:** the helper moves only the encounter's `field_scheduled_date`. Each measurement
  keeps its own `field_date_measured`, and "previous" lookups read that — so the value
  still counts as today's. Move the encounter's measurements to its date too (drush:
  set `field_date_measured`, `node_save`), sync, and confirm the date on the device
  before trusting any "previous" or "no previous" result.

## Chaining registration helpers from the wrong screen

- **Symptom:** a second `create…AndStart…Encounter` in one command fails waiting for
  `.icon-task-clinical`.
- **Wrong conclusion:** the app or the helper is broken.
- **Rule:** registration helpers start from the main menu. Between fixtures,
  `page.goto('/')` and wait for `.wrap-cards` first.

## Testing a "page loads its data" fix with the data already loaded

- **Symptom:** a fix for a page that never fetched something passes — but the data had
  just been entered on the same tablet, so it was in the app's memory anyway.
- **Wrong conclusion:** the fix is verified.
- **Rule:** when a PR adds a fetch, reload the app (`page.goto('/')`) between creating the
  data and opening the page under test, so the page has to load it itself. The recording
  carries on through a reload.

## A `sed` or `head` without a file waits for input

- **Symptom:** a Bash call that ran the driver fine never returns and is moved to the
  background.
- **Wrong conclusion:** the driver hung.
- **Rule:** every filter in a chain needs its input — a file or a pipe. A stray
  `sed -n '…'` with neither reads the terminal forever.

## Guessing node type names in a backend query

- **Symptom:** after a successful sync, `h.common.queryMeasurementNodes(name, ['height', …])`
  reports every measurement missing.
- **Wrong conclusion:** the upload failed.
- **Rule:** measurement node types carry the module's prefix (`nutrition_height`, not
  `height`), so guessed names match nothing. Use the module's own query helper (`h.nutrition.queryBackendNodes(name)`) or
  read the types from the e2e spec for that encounter.

## Overlaying from a merge base with a stale local develop

- **Symptom:** the overlay copied `package.json`, `package-lock.json`, `gulpfile.js` and `elm.json` along with the PR's five Elm files, and overwrote a lock file the user had modified locally.
- **Wrong conclusion:** `git diff $(git merge-base develop $b) $b` lists the PR's files.
- **Rule:** local develop can be behind origin, so the merge base drags in commits already on origin/develop. Take the file list from `gh pr diff <n> --name-only`, and check `git status --short -- $files` is empty before checking out over them.

## A scripted step after a helper that already finished the flow

- **Symptom:** prenatal Next Steps ended on the main menu, and the script's own "Pause Encounter" click then waited 10 s and failed, leaving a dead tail on the video.
- **Wrong conclusion:** the pause did not happen.
- **Rule:** read what a helper does at its end before adding a step after it. `completeNextSteps` presses Pause Encounter on the Wait task itself.

## Trusting the form straight after Save

- **Symptom:** after Save, the reopened form showed the entered values, and the run called them saved.
- **Wrong conclusion:** the data is stored, uploaded and readable by other devices.
- **Rule:** the form after Save shows the clicks. Prove the upload (Remaining for Upload: 0), reload and reopen it, then re-pair and open it again (SKILL.md, Proving the data was saved).

## Checking for an activity card before the encounter page has drawn it

- **Symptom:** straight after closing the progress report, a script found no History card in To Do, switched to Completed, and then failed there.
- **Wrong conclusion:** the activity moved to Completed, or the app lost it.
- **Rule:** `isVisible()` does not wait. Click `#pending-tab`, then `waitFor` the card a few seconds before falling back to `#completed-tab`. The same holds for a dialog: an `isVisible({ timeout })` check missed the END ENCOUNTER? modal, leaving the visit open. `waitFor` the button you must press.

## A check over an empty collection passes

- **Symptom:** "no Next Steps card" passed, but the `.card` list it searched was empty — the encounter page draws no `.card` at all.
- **Wrong conclusion:** the activity is absent.
- **Rule:** before asserting that something is absent from a list, assert the list is not empty, or read a counter the page prints ("To Do (0)"). An absence proven by a selector that matches nothing proves nothing.

## A server-side edit of a measurement skips what the app does after a save

- **Symptom:** a test record changed with drush looked right, but the Case Management results record still named the test.
- **Wrong conclusion:** the PR leaves the entry open.
- **Rule:** saving a lab test in the app also rewrites the encounter's results record (`generate…LabsTestAddedMsgs`); a drush edit does not. A server-built fixture stands only for the record edited — say which follow-on records it leaves stale, and do not judge them.

## Reading a Dashboard figure before its data loads

- **Symptom:** straight after opening the CHW Dashboard, Case Management "Home Visit" read 0; a minute earlier it read 3.
- **Wrong conclusion:** the figure changed, or the baseline is 0.
- **Rule:** `page.goto('/')` reloads the app, and the cards read 0 until follow-ups load. Poll the value until it holds for a few seconds before recording it.

## `backdateEncounter` also ends the visit

- **Symptom:** a scenario needs a visit started yesterday and still open; the helper's backdate would have left it ended.
- **Wrong conclusion:** the helper moves only the start date.
- **Rule:** `h.common.backdateEncounter` sets both `value` and `value2` of `field_scheduled_date`, and `value2` is the end date (null = open). To keep a visit open, set only `value` in your own drush script.

## Reloading as a CHW asks for the village again

- **Symptom:** after `page.goto('/')` as CHW, waiting for `.wrap-cards` times out on a "VILLAGE" screen.
- **Wrong conclusion:** the sign-in was lost or the app hung.
- **Rule:** a full load makes a CHW pick the village again. Click "Akanduga at Mbirima" if it shows, or move by in-app navigation. The nurse's health centre choice survives a load. `h.acuteIllness.navigateToParticipantPage` calls `page.goto('/')` when the main menu is not showing, so it runs into this too (a dead 10 s video on PR #2457).

## Playwright's `page.clock` stalls the app

- **Symptom:** with `page.clock.setSystemTime(...)`, a new nutrition visit's page showed a spinner for over a minute.
- **Wrong conclusion:** the app cannot load a visit created on that date.
- **Rule:** `page.clock` fakes the page's timers too, and once installed it stays until the driver restarts. To change the date, shift only `Date` (recipe in app-map, The QA driver).

## A shifted page date leaves the service worker on the real date

- **Symptom:** on 1 October (shifted), a new antenatal and an acute illness follow-up were missing from the dashboard and from Case Management until the page was reloaded.
- **Wrong conclusion:** the app does not show new follow-ups straight away. At the real date it does.
- **Rule:** with a shifted date, reload before reading any count, and say so in the report. Recheck anything odd at the real date before calling it a bug.

## The participant page's back arrow goes to the search page

- **Symptom:** a script waiting for the main menu after one back click timed out on "SEARCH EXISTING PARTICIPANTS".
- **Wrong conclusion:** navigation broke.
- **Rule:** from a participant page, press back until `.wrap-cards` shows, or reload to `/`.

## A fixture that never reaches the defect passes on both builds

- **Symptom:** the nurse's OPV form for a child followed by both programs showed doses 1, 2 in order and the right date range, with the PR.
- **Wrong conclusion:** the fix is verified. The same screen on develop showed the same: with dose 1 at Child Scorecard and dose 2 at Well Child, develop's merge happened to come out in order.
- **Rule:** for an ordering or merge fix, open the screen under test on develop first, with the same data. Swap the overlaid files back, wait for gulp, then apply the update in the driver. Only a fixture where develop shows the defect is evidence; keep the others as regression rows.

## A scripted form flow that forgets a follow-up question

- **Symptom:** after recording dose 2 "given previously", the script pressed Save, and the click failed on a disabled button.
- **Wrong conclusion:** the save broke.
- **Rule:** an Immunisation form asks again after each recorded dose while another is due. Work out from the dates which questions follow, and script each answer.

## `qa.form()` calls a Save button disabled when it has neither class

- **Symptom:** on prenatal Next Steps › Next ANC Visit, `qa.form()` reported `save: "disabled"`, while the screenshot showed a bright, pressable SAVE.
- **Wrong conclusion:** the button is off, so its Save "doing nothing" is expected.
- **Rule:** `qa.form()` reads `active` as enabled and anything else as disabled. `viewEncounterActionButton` sets neither class when allowed. Check for the `disabled` class, and look at the screenshot.

## Opening a To Do activity after coming back from the Completed tab

- **Symptom:** `completePregnancyDating` failed waiting for `.icon-task-pregnancy-dating`, though Pregnancy Dating was still to do.
- **Wrong conclusion:** the PR removed the activity, or dating was already saved.
- **Rule:** the encounter page keeps the tab it last showed. After opening an activity from Completed and pressing back, it is still on Completed. Click `#pending-tab` before a helper opens a To Do card.

## Chromium hands back a cached location fix

- **Symptom:** after `setGeolocation` to a new position, the registration form still showed the previous one.
- **Wrong conclusion:** the app kept a stale reading in memory.
- **Rule:** Chromium returns its last fix while it is younger than the request's `maximumAge` (60 s on the PR, 10 min before). Wait past that age, or restart the driver, between positions. Your own `getCurrentPosition` probe also refreshes the cache.

## `context.setOffline(true)` does not stop the app's sync

- **Symptom:** persons registered "offline" were on the server minutes later, and their downloaded copies replaced the tablet's.
- **Wrong conclusion:** the tablet stayed offline, so local-only state would last.
- **Rule:** the sync still ran. Do not plan a scenario on keeping a record local; treat any record as downloaded within about a minute of upload.

## `page.reload()` keeps the page you were on

- **Symptom:** after a sync check on Device Status, `page.reload()` then waiting for `.wrap-cards` timed out after 60 s, and the dead minute landed on the recording.
- **Wrong conclusion:** the app failed to load after the reload.
- **Rule:** a reload keeps the hash route. To reload onto the main menu, `page.goto('/')` first, then `page.reload()`.

## Reading button text with `innerText`

- **Symptom:** a check on the location picker's buttons expected "Nyange Health Center" and got "NYANGE HEALTH CENTER".
- **Wrong conclusion:** the picker shows a different name.
- **Rule:** `innerText` returns text as CSS draws it, and the app's buttons are uppercased by CSS. Read labels with `textContent` (`allTextContents()`) to compare with the data.

## `$` in a grep pattern for an Elm name is an anchor

- **Symptom:** `grep -c "Pages\$NCD\$Utils\$labsResultsWithTestAdded" Main.js` printed 0, although develop's bundle holds that function.
- **Wrong conclusion:** the bundle is mangled, or gulp serves a different build.
- **Rule:** Elm's compiled names contain `$`, which grep reads as end of line. Search them with `grep -F` (fixed string).

## Holding the download across a save that does not diagnose

- **Symptom:** a develop control held the download across the CHW Vitals save and showed "no popup, stored none" — but without a hold the diagnosis only arrives at the Acute Findings save.
- **Wrong conclusion:** develop reproduces the defect.
- **Rule:** before timing anything around a save, run the flow once and note which save brings the popup. Hold across that one; e2e comments name the activity, not the tab.

## A main tree whose develop is far behind origin

- **Symptom:** local `develop` was 110 commits behind `origin/develop`, and the PR touched files that origin had also changed.
- **Wrong conclusion:** overlaying only the PR's files gives the PR's build.
- **Rule:** compare `git diff --name-only HEAD origin/develop -- client/`. If it is not empty, overlay those files from `origin/develop` first (also the develop control), then the PR's. Restore all of them after.

## Dismissing a modal, then a helper that checks for it

- **Symptom:** after my own Continue click, `completePriorTreatment` failed hovering the same modal's Continue.
- **Wrong conclusion:** a second popup appeared.
- **Rule:** the modal fades out while `isVisible` still says yes. After dismissing, `waitFor({ state: 'hidden' })` before calling a helper that dismisses popups itself.

## A local-time `Date` handed to the date picker

- **Symptom:** an ultrasound entered as 3 October was stored as 2 October, and the EDD moved by a day.
- **Wrong conclusion:** the form or the encounter's date shifted it.
- **Rule:** driver scripts run in Node on the host's time zone, while the page runs in UTC. `new Date(2026, 9, 3)` is 2 October in UTC. Build dates as `new Date('2026-10-03T12:00:00Z')` or `Date.now() - n * 864e5`.

## A fixture "at another health centre" registered at Nyange

- **Symptom:** women registered while signed in at Muhondo carried `hc: 4` (Nyange) in their records.
- **Wrong conclusion:** the record reads the wrong shard.
- **Rule:** `registerAdult` always picks Nyange as Registering Health Center. For another centre, re-shard on the server (app-map, Dashboards) or fill the select by hand.

## Moving a visit across a birthday

- **Symptom:** a woman registered "aged 41" had no `age` risk after her visit was moved back a day.
- **Wrong conclusion:** the age rule is off by one.
- **Rule:** `registerAdult` sets the birth date to today minus N years, so moving any visit earlier makes her N−1. Register one year older than the age wanted at the moved visit.

## Recording admin pages with the Chrome extension

- **Symptom:** a GIF of four Time filter states showed two; zoomed and scaled screenshots were not captured.
- **Wrong conclusion:** the GIF is the evidence for every state checked.
- **Rule:** check values in Chrome if asked, but record admin pages with the QA driver. Its browser opens them after a `drush uli` link (app-map, Dashboards).

## Evidence below the fold of a recorded form

- **Symptom:** checks on a Lab Results tab passed, but the video's frame showed only the tab's header and date; the answer under test sat below the 1024 px viewport.
- **Wrong conclusion:** the recording is the evidence for what the checks read.
- **Rule:** the activity pages scroll an inner container, so `scrollIntoView` does not move them. After opening the tab, `page.mouse.move(400, 900)` then `page.mouse.wheel(0, 900)`. Check one frame per test before the next row changes its data.

## Changing a fixture before its recordings are checked

- **Symptom:** a server edit for a later row changed the record an earlier row's video showed. Re-recording that row meant undoing the edit, syncing, recording, and editing again.
- **Wrong conclusion:** a row is done once its checks pass.
- **Rule:** a row is done when its frame shows the evidence. Check frames before any step that changes the shared fixture.

## Restoring the main tree after a develop overlay

- **Symptom:** `git checkout HEAD -- <overlaid files>` failed on one path and restored nothing.
- **Wrong conclusion:** the tree is back on `develop`.
- **Rule:** a file new on `origin/develop` does not exist in HEAD, and one bad path aborts the whole checkout. Remove those files, then check the rest out, and confirm `git status` lists only the user's own changes.

## Taking a fixed id from memory into a check

- **Symptom:** a cold-worker registration "failed" its shard check: expected Nyange `5f89c5f3-…`, got `725a9a6f-…`.
- **Wrong conclusion:** the save went to the wrong health centre.
- **Rule:** `725a9a6f-…` was Nyange; the uuid in app-map was stale. Before checking a stored id, read it from the server (`field_uuid` of the nid) in the same run. A failed check that created a record means a re-run under a new name.

## Clicking an activity card straight after the save that returned to the encounter

- **Symptom:** a loop reopening Pregnancy Dating from Completed timed out on the card's click in its second round. The same click worked a second later.
- **Wrong conclusion:** the activity left Completed, or the save broke the page.
- **Rule:** after `saveActivity`, wait about a second, click the tab you want (`#completed-tab`) explicitly, then the card.

## Enabling a feature by a flag name that nothing reads

- **Symptom:** `drush vget hedley_admin_feature` listed `stock_management_enabled: 1`, so the flag looked on.
- **Wrong conclusion:** Stock Management is enabled; a missing card would be a bug.
- **Rule:** an old variable can outlive a rename. Check the name against `hedley_admin_get_available_features()`
  before trusting a flag, and set the name listed there.

## Judging a race from the final state of one develop run

- **Symptom:** a develop control for "the second save overwrites the first" ended with the record correct, so develop looked fine.
- **Wrong conclusion:** the defect does not reproduce locally. The two saves did disagree; arrival order decided which one stood, and that run happened to land the correct one last.
- **Rule:** when a fix is about two saves of one record, read each save, not the final state: the server's `node_revision` rows (with the `field_revision_*` tables) or the upload rows in `shardChanges`.

## Reading the upload queue after a fast sync took it

- **Symptom:** a check on the `shardChanges` rows added by a save found none, three seconds after the save.
- **Wrong conclusion:** the save queued nothing.
- **Rule:** with `syncSpeed` idle at 5 s, rows upload and leave the queue within seconds. Read the server revisions instead, or check the queue in the same command, straight after the save.

## Picking a lab test whose result brings Next Steps

- **Symptom:** a control meant to end the recurrent phase on the last lab result stopped on the encounter page with Next Steps to do.
- **Wrong conclusion:** the phase-end save does not happen on develop.
- **Rule:** an HIV result at the recurrent phase brings HIV health education into Next Steps, so the phase ends on that save, not on the result. Read `expectNextStepsTask` before choosing the tests. Syphilis, Hepatitis B and Hemoglobin (12) results bring none.

## Assuming the recurrent vitals recheck is dropped on a later day

- **Symptom:** a check that Examination is not offered the day after the first visit failed.
- **Wrong conclusion:** the PR offers it wrongly. The recheck is expected whenever the first-visit BP was marginal, whatever the day.
- **Rule:** take a screen's expectations from its `expect…` function, not from a nearby rule on the labs entry (`labsResultsTestData` is the one that looks at the day).

## Posting attached videos next to text

- **Symptom:** `gh pr comment --attach` (2.103) turned each `![](file.mp4)` into a `[name.mp4](url)` link under the caption line, and the comment held no `<video>`.
- **Wrong conclusion:** the upload failed, or videos cannot be posted.
- **Rule:** after posting, count `<video` in the comment's `body_html`. A player needs the bare URL alone in its own paragraph: rewrite each link to a blank line, the URL, a blank line, then PATCH the comment.

## Setting a Drupal date field through the wrapper with a timestamp

- **Symptom:** `$w->field_date_concluded->set(strtotime('+35 days'))` stored `2026-12-06 02:00:00`, not midnight like the app's saves.
- **Wrong conclusion:** the server edit stored the date the tablet will read as given.
- **Rule:** the wrapper converts the timestamp with the site's time zone. For a fixture, set the raw value (`$node->field_date_concluded[LANGUAGE_NONE][0]['value'] = gmdate('Y-m-d 00:00:00', …)`, `node_save`) and read it back.

## A server edit of a labs entry before the tablet's save reached the server

- **Symptom:** none here, but the tablet's queued save of the entry would have replaced the edit on upload.
- **Wrong conclusion:** the entry on the server is the one the tablet just saved.
- **Rule:** before editing an entry on the server, poll it until it shows the tablet's last save (its completed tests or date), then edit, then wait for the tablet's `shards` row to show the edit.

## A helper that skips a tab it was given no value for

- **Symptom:** `completeNutritionAssessment(page, { height, weight })` for a 3-year-old returned on the MUAC tab, Save off, the activity still To Do.
- **Wrong conclusion:** the helper finished the activity.
- **Rule:** the helper fills only the tabs it has options for. Read the reply's tabs, and pass every value the child's age brings (MUAC from 6 months; head circumference under 36 months, for a CHW visit too). Falling in again cost two continuation videos on PR #2455.

## Drafting the PR report with the Write tool in a subagent

- **Symptom:** Write refused the drafted `report.md` as a "report file" in a watch-mode subagent.
- **Wrong conclusion:** the report cannot be posted from a subagent.
- **Rule:** write the post script's input with a Bash heredoc in the scratchpad; it is tool input, not a report file.

## Expecting develop's defect exactly as the issue words it

- **Symptom:** the issue said a rejected character "stays in the box"; on develop the box dropped it and kept the digits after it (`724/50-17` became `7245017`).
- **Wrong conclusion:** the control does not reproduce the defect, or the build is wrong.
- **Rule:** an issue's account of the symptom can be off in detail. Record what develop actually shows; the control proves the defect when the searched ID cannot be found, whatever the box shows.

## Sharing a scratchpad folder with an earlier run

- **Symptom:** the scratchpad's `qa/` folder already held another PR's `report.md`, `recordings.md` and scripts.
- **Wrong conclusion:** the files there belong to this run.
- **Rule:** keep each run's scripts and drafts in `scratchpad/qa<pr>/`, so a post never picks up another PR's report.

## Pairing videos with captions by hand

- **Symptom:** the drafted recordings comment put the upload video under "test 4", whose video was the other-charts comparison.
- **Wrong conclusion:** the captions match the files because the names look alike.
- **Rule:** list the files the draft attaches (`grep -o 'qa-<pr>-[a-z0-9-]*\.mp4'`), numbered, and read each against its caption before posting.

## Showing a downloaded file by leaving the page

- **Symptom:** a CSV opened with `page.goto('file://…')` started a second download instead; shown with `page.setContent`, it flashed for a millisecond in the video, out of order.
- **Wrong conclusion:** the video shows the file's contents.
- **Rule:** keep the same document while recording. Put the file's text in a fixed `div` overlay with `page.evaluate`, scroll that, then remove it.

## Checking a report the moment it is chosen

- **Symptom:** a check that Demographics "still loads" at a health-centre scope failed: the page showed only the date inputs.
- **Wrong conclusion:** the PR broke the other reports at that scope.
- **Rule:** most Statistical Queries reports render only after a date range is set (`h.reports.setDateRange`); Nutrition needs none. Read the page before asserting on it.

## A probe that runs the whole scenario spends the fixture

- **Symptom:** a script meant to check that a Case Management entry was listed also pressed YES, unrecorded. It created the encounter the develop control was meant to show, and the entry vanished.
- **Wrong conclusion:** the probe changed nothing, so the recorded run could follow.
- **Rule:** a probe stops before the first action that writes. Undoing one costs server edits: mark the stray encounter `field_deleted` 1, and clear the follow-up's `field_date_concluded`, which YES sets.

## A shell loop of recordings that carries on after a failed setup

- **Symptom:** a navigation step failed for the first child, and the loop still recorded both children's scenarios, producing two dead 10-second videos.
- **Wrong conclusion:** each iteration checks its own result.
- **Rule:** end each setup command in a loop with `|| break`, and check its `ok` before starting the recording.

## Building a fixture on a build that would mishandle it

- **Symptom:** on develop, opening a child's open CHW visit through the participant page would have created a new visit, because the fixture's second participant was the one develop picks.
- **Wrong conclusion:** fixture steps run the same on any build.
- **Rule:** finish every fixture step that goes through the screen under test before adding the server-side data that triggers the defect. If that order is impossible, hide the data for a while (`field_deleted` 1, sync), then restore it.

## Waiting on gulp with `pgrep -f` on the compiler's command line

- **Symptom:** a Monitor waiting until `pgrep -f "elm make …/Main.elm"` found nothing never ended, though Main.js had long been rebuilt. A `pkill -f` to stop those monitors then killed its own shell (exit 144).
- **Wrong conclusion:** gulp was still compiling.
- **Rule:** `pgrep -f` / `pkill -f` match the waiting script's own command line. Look for the compiler as `ps -eo pid,cmd | grep "[/]usr/bin/elm make"`, and judge the build by a name in `client/serve/Main.js` (`grep -cF`).

## Encounter-reading helpers that leave the Completed tab open

- **Symptom:** after a scripted read of both encounter tabs, `completeDangerSigns` failed waiting for `.icon-task-danger-signs`; a second take of the preparation video was needed.
- **Wrong conclusion:** Danger Signs was not offered.
- **Rule:** the same pit as "Opening a To Do activity after coming back from the Completed tab", met again by a reader script. Any script that clicks `#completed-tab` ends by clicking `#pending-tab`.

## A screen that looks the same with no data at all

- **Symptom:** on a re-paired device, the participant page of a woman whose pregnancy had ended showed First Antenatal and Postpartum on, Record Pregnancy Outcome off.
- **Wrong conclusion:** the concluded pregnancy came down. A woman with no pregnancy on the device gets exactly the same buttons.
- **Rule:** when the expected screen equals the empty one, prove the download another way: read the record from IndexedDB `shards` on the new device.

## Timing a sync resend from the server's side

- **Symptom:** a held download's copy reached the server 20 s after the page sent it, and an "extra" request in the window turned out to be the newer request's own 30-second resend.
- **Wrong conclusion:** the build under test sends a request it should not.
- **Rule:** Chrome holds a second GET to the same address for up to 20 s while the first is open, and every copy of a download has the same address. The app's clock moves every 10 s. Time scenarios from the page's own request log, and keep windows short of the next resend.

## Waiting on a log line that existed before the step

- **Symptom:** "wait for the copy to answer" matched an authority reply from before the hold was set, so the next hold caught the wrong request.
- **Wrong conclusion:** the scenario ran as planned.
- **Rule:** when waiting for an event in a log, require it to come after the step that should cause it (compare timestamps or ids).

## Taking "the week 20 line" as one comparison

- **Symptom:** a diabetes control entered a sugar result at 20 w 1 d for a 19 w 5 d visit, and develop stored `diabetes`, the same as the PR would.
- **Wrong conclusion:** develop does not show the defect for diabetes.
- **Rule:** the lines differ: hypertension splits at `< 20` / `>= 20`, diabetes at `<= 20` / `> 20`. Read each rule's comparison and put the entry day past it (21 w 1 d). A shifted clock can place the visit itself on any day.

## Building a fixture's dates from Node while the page clock is shifted

- **Symptom:** none here; a visit created at a +3-day page offset would have read 3 days older than planned.
- **Wrong conclusion:** `Date.now() - n days` in a driver script is the page's today.
- **Rule:** driver scripts run on the real clock. With `qaDateOffset` set, add the offset (read it from the page's localStorage) to any date a form is given.

## Pairing videos with captions by hand (met again)

- **Symptom:** two preparation captions in the drafted recordings comment named each other's videos.
- **Wrong conclusion:** none: the numbered listing of attached files caught it before posting.
- **Rule:** keep running that listing; when develop and PR fixtures share a name pattern, the numbers in the file names do not follow the caption order.

## Planning a reproduction from the entry's mechanism alone

- **Symptom:** a B-548 scenario built on "only the first pending child is loaded" saw the correct behaviour: tapping a child loads that child's data through `Pages/Activity/Update.elm` (`SetSelectedParticipant`), which the entry never read.
- **Wrong conclusion:** the reproduction failed, so the defect is not real. A narrower case (child shown without a tap) did reproduce.
- **Rule:** before planning, read every path that can load the data — the page's `Fetch.elm` and the out-messages of its `Update.elm` — and aim the defect scenario at the case none of them covers.

## One long scripted command that writes data and reports only at its end

- **Symptom:** a develop oracle run saved four group weights, then failed on its last step; the reply held no values, and the fixture could not run again.
- **Wrong conclusion:** a failure costs only a re-run.
- **Rule:** a script that writes returns nothing if a later step fails. `qa.log` each step's values as soon as it reads them, or end the command before the next write.

## Taking a tap as proof the child's data is loaded

- **Symptom:** on develop, a tapped child's request log showed the child's fetch, so the child looked loaded; its Nutrition save then gave no assessment and Weight showed no previous value.
- **Wrong conclusion:** the tapped child is loaded, as the issue and the backlog entry said.
- **Rule:** the tap's fetch is one-shot and loads one level. Judge loading by a screen it changes (Weight's "Previous measurement"), not by a request.

## A global set in an earlier driver command

- **Symptom:** a new request listener never recorded anything; an older `globalThis.__reqlog` from an exploring command already existed, so the guard skipped installing it.
- **Wrong conclusion:** the page made no such requests.
- **Rule:** globals live as long as the driver. Give a new listener a new global name, or remove the old one.

## Reading the group assessment from the `nutrition` node

- **Symptom:** after popups showed "Moderately underweight", every group `nutrition` node's `field_nutrition_assesment` was empty on both builds.
- **Wrong conclusion:** the save dropped the assessment, so the PR broke it.
- **Rule:** the group engine updates that node only when the assessment changes with the save. Read the `follow_up` node, and compare with develop on a loaded child before blaming the change.

## Taking the encounter id from the end of an activity URL

- **Symptom:** after a Nutrition save, the script's read of the encounter's stored indicator returned null, and the control needed a second command.
- **Wrong conclusion:** the save stored no indicator.
- **Rule:** an activity page's route is `#prenatal-activity/<uuid>/examination`, so `split('/').pop()` gives `examination`. Take the id with a uuid regex.

## Running the skill from a main tree behind origin

- **Symptom:** the main tree's `develop` was five commits behind `origin/develop`, and two of them changed this skill (hold-row rules, the report's first line).
- **Wrong conclusion:** the SKILL.md loaded at the start is the current one.
- **Rule:** at Step 2, `git diff HEAD origin/develop -- .claude/skills/qa-tester/` and follow any newer rules for the run.

## A server-built person the tablet cannot decode jams the whole health centre

- **Symptom:** after `h.familyNutrition.addChildViaDrush`, `syncAndWait` timed out with Nyange on "Status: Downloading", Remaining 0 / 0. The same download went out every 30 s and got a 200 back.
- **Wrong conclusion:** the server is slow, or the PR broke sync.
- **Rule:** read Device Status › Error log first. It said `mode_of_delivery` "svd is not a recognized ModeOfDelivery": the helper writes `svd`, a value the client does not know. Every device syncing that centre stalls until the node is fixed (set `svd-no-episiotomy`, `node_save`). After any server-built record, sync once and check the Error log before going on.

## Un-picking the last NCDA ANC month answers the question No

- **Symptom:** a boundary script picked month 1, un-picked it, and the next check found no month grid at all; the answer read No.
- **Wrong conclusion:** the tap missed and hit "No", or the PR broke the grid.
- **Rule:** every NCDA host's `ToggleANCVisitDate` sets the answer to No when the picked set becomes empty. Keep one month picked while testing pick and un-pick of others.

## Tagging form inputs with ids, then clicking them after a re-render

- **Symptom:** a generic NCDA filler collected every unanswered yes/no, set an id on each, and its second click waited 10 s for an id that was gone.
- **Wrong conclusion:** the question disappeared.
- **Rule:** an answer can reveal a question and Elm rebuilds the nodes, dropping ids it did not set. Answer one question, then scan the form again.

## Looping over a fixed number of growth charts

- **Symptom:** a recorded loop over charts 1–4 timed out for a 6½-year-old, leaving a dead 10 s tail; the child had to be registered again and re-recorded.
- **Wrong conclusion:** the report failed to draw a chart.
- **Rule:** the chart count depends on age: four under 60 months, three after (app-map). Loop over the `svg` elements that hold `line.st18`, not a fixed list of indexes.

## Planning a Burundi row in an unattended run

- **Symptom:** `ddev drush vset hedley_general_site_name burundi` was refused as a change to a shared resource, and setting `site` in the test browser's `syncInfoGeneral` (directly, then from an init script) still read `rwanda` after the reload.
- **Wrong conclusion:** a device-only edit stands in for the server setting.
- **Rule:** the running app writes `syncInfoGeneral` back, so the site follows the server. A watch run that needs Burundi reports the row as blocked, unless whoever started it already set the server variable, with approval (`drush vget` reads `burundi`, and the device's `syncInfoGeneral.site` confirms it after a fresh pairing). Do not fake the sync reply to get past it.

## An attachment upload that fails part-way leaves a posted comment

- **Symptom:** `gh pr comment --attach` ended with HTTP 408 on one video, yet the comment existed, with one player and raw `client/qa-recordings/…` paths for the rest.
- **Wrong conclusion:** a failed command posted nothing.
- **Rule:** after a failure, read the PR's comments. Post again in full, check every video has its `<video`, then delete only the partial comment your own command made.

## Installing a page hook before the fixture finishes

- **Symptom:** a request-watching hook set with `page.evaluate` read as undefined a step later: `Cannot set properties of undefined`.
- **Wrong conclusion:** the evaluate call failed, or the app removed the global.
- **Rule:** registering a family reloads the page (the attendance and relationship pages navigate away), and a reload wipes `window`. Install page hooks after the last fixture step, right before the scenario.

## Repeating a tap inside a multi-step form

- **Symptom:** the group NCDA has six steps, and repeating every Save tap would have advanced two steps at once and skipped a step.
- **Wrong conclusion:** the double-tap scenario cannot be run on that form.
- **Rule:** repeat the tap when the save's request leaves, not on every click: in the `XMLHttpRequest.send` wrapper, on the POST of the type under test, click the last clicked button once.

## Waiting for a download at the default sync speed

- **Symptom:** a server edit did not change an open page in over three minutes, against the backlog entry's prediction.
- **Wrong conclusion:** a download does not cause the defect.
- **Rule:** the default loop runs every 10 minutes. Set `syncSpeed` idle 3000 first, and check the device's `shards` row and `lastFetchedRevisionId` before reading the result.

## Expecting a diagnosis's name to show every part of its meaning

- **Symptom:** a check that a positive-and-pregnant follow-up's popup names pregnancy failed, on the right build with the right data.
- **Wrong conclusion:** the PR shows the wrong diagnosis.
- **Rule:** the English label of `DiagnosisMalariaUncomplicatedAndPregnant` is the same as plain uncomplicated malaria. The stored `acute_illness_diagnosis` tells them apart; read `Translate.elm` before writing a check on a label, and prefer the stored value.

## Assuming a child's first visit goes the way an adult's does

- **Symptom:** `completePriorTreatment` timed out waiting for the encounter page on a nurse's 5-month-old with a cold.
- **Wrong conclusion:** the helper is broken, or the page did not save.
- **Rule:** when the diagnosis brings a next step, the save that completes it opens Next Steps behind the popup, before Prior Treatment is done. Do Next Steps first and read `Pages/AcuteIllness/Activity/Utils.elm`'s first-encounter order before chaining helpers.

## A substring that also matches longer names, and a name below the fold

- **Symptom:** `.follow-up-entry` picked with "Qa2493P1" matched P10–P12 in a list of a dozen entries, and the entries asked about sat below the 1024 px view of the video.
- **Wrong conclusion:** the recording shows the entries it reads.
- **Rule:** match with a regex that ends the name (`/Qa2493P1(?!\d)/`) and scroll the list before the frame you rely on.

## A long chain of driver commands in one Bash call

- **Symptom:** a shell call chaining three recorded controls and two capture loops returned "moved to the background after 180s", with its output cut off.
- **Wrong conclusion:** the driver hung, or the rest of the chain did not run. It kept running.
- **Rule:** keep each Bash call under three minutes, or write every result to a file (`> res-<name>.json`) and read those files; never rely on the printed output of a long chain.

## Ending a recording on a long Case Management list

- **Symptom:** every recorded row ended with the filter just pressed, and the checked name sat far below the 1024 px view in the Home Visit list (16 QA entries in front of it).
- **Wrong conclusion:** a passing `qa.check` makes the video the evidence for that row. It showed only other people's entries.
- **Rule:** finish a recorded list check by scrolling the entry into view and holding a second or two, and look at the last frame before the next fixture. Case Management lists keep every past run's entries, so the row under test is rarely above the fold.

## Restarting the driver fresh before the develop fixtures uploaded

- **Symptom:** a develop control (37 weeks, dipstick read at the visit) was missing from the server's diagnoses query; the other controls were there.
- **Wrong conclusion:** the save failed, or develop drops the encounter.
- **Rule:** `qa.sh start --fresh` throws the old profile away, queued uploads included. Before restarting to load the PR build, `syncAndWait` and confirm Remaining for Upload: 0.

## A Next Steps page that opens behind a diagnosis popup

- **Symptom:** `qa.click('.icon-back')` on prenatal Next Steps timed out: "`<div class="overlay">` intercepts pointer events".
- **Wrong conclusion:** the page hung, or the save broke.
- **Rule:** prenatal Next Steps (visit and Lab Results) opens behind a "Patient shows signs of …" popup whenever a diagnosis is made, emergency or not. Press its CONTINUE before any other click.

## Taking "the last row of a type" as the fixture's record

- **Symptom:** a probe of the newest `core_physical_exam` and `vitals` rows showed a normal abdomen and 120/80, against a fixture saved with tenderness and 165/115.
- **Wrong conclusion:** the form did not save what was entered.
- **Rule:** `shards` holds every Nyange patient, in no useful order. Find the person by label, then filter rows by `person`.

## Filling the dipstick result by its option labels

- **Symptom:** a filler that chose "+1" in every select holding a "+1" option also set glucose to +1.
- **Wrong conclusion:** none here; the diagnoses happened not to depend on it, but the control did not match the PR fixture.
- **Rule:** prenatal Urine Dipstick protein and glucose selects have the same options (0, +1 … +4). Pick each select by its position (protein, pH, glucose) or its label.

## Reading the service worker's cache by a bare path

- **Symptom:** a check that the browser runs the PR build read `caches.match('/Main.js')` and got "no cache entry".
- **Wrong conclusion:** the page is not running a cached build, or the overlay never reached the browser.
- **Rule:** the precache key carries `?__WB_REVISION__=<hash>`. Walk every cache's keys for `Main.js` and test that body for the overlay's name.

## Waiting on a result file inside one long Bash call (met again)

- **Symptom:** a `timeout 600 … until [ -s file ]` wait was moved to the background after 180 s, its summary lost.
- **Wrong conclusion:** none here, but the same pit as "A long chain of driver commands in one Bash call".
- **Rule:** cap each wait at about 175 s and repeat it, or rely on the background task's completion notice.

## Expecting both immunisation answers to stay on screen after "will receive today? Yes"

- **Symptom:** a develop control's check that DTP showed "prior to today? No" and "today? Yes" failed: only the today question was left.
- **Wrong conclusion:** develop dropped the first answer.
- **Rule:** the form hides "prior to today?" once "will receive today?" is Yes. Read the form builder's conditions before scripting a check; also, `qa.form().save` reads `enabled` / `disabled`, not `active`.

## A compound shell loop refused by the safety check

- **Symptom:** one Bash call that registered a fixture and ran three recorded tests in a `for` loop with nested `$( … )` was refused as an unreadable `rm` command, though it held no `rm`.
- **Wrong conclusion:** the command ran, or a workaround is needed.
- **Rule:** keep driver calls plain: write small runner scripts (`run.sh <name> <prelude> <files…>`) into the scratchpad once, then call them one test per Bash call.

## Picking a Next Steps tab by its icon

- **Symptom:** a develop control's reader found no Medication Distribution tab after the recheck, so the helper saved the form before its text was read.
- **Wrong conclusion:** develop offers no medication there. It offered Methyldopa; reopening the saved form from Completed showed it.
- **Rule:** the recurrent Medication Distribution tab carries no `icon-next-steps-treatment`. Pick Next Steps tabs by label text, and read a form before the step that saves it.

## Starting a waiter on a background driver run

- **Symptom:** while a recorded visit ran in the background, two `until … grep` waiters each hit the Bash limit and became background tasks of their own.
- **Wrong conclusion:** waiting in a foreground loop is how to get the result.
- **Rule:** the same pit as "A long chain of driver commands in one Bash call". A run started with `run_in_background` sends its own notice; wait for it and start no waiter.

## Overlaying a stacked PR's files onto a develop that moved on

- **Symptom:** the PR's branch was cut before develop merged another PR that changed the same two Elm files.
- **Wrong conclusion:** checking the PR's files out over develop gives the PR's build, and develop is its control.
- **Rule:** build both trees with `git merge-tree --write-tree origin/develop origin/<branch>` (and the parent branch for a stacked PR), check the files out from those trees, and use develop plus the parent as the control.

## `endPrenatalEncounter` returning on a disabled End Encounter

- **Symptom:** the next day's Subsequent Antenatal button stayed disabled; the earlier visit's `field_scheduled_date` end was still NULL.
- **Wrong conclusion:** the helper ended the visit, so the later visit can start.
- **Rule:** the helper force-clicks End Encounter, so a disabled button passes silently. Check the stored end; end a fixture visit with `backdatePrenatalEncounter(name, days)` after upload.

## `completeTreatmentReview` answers Yes to missed doses and adverse events

- **Symptom:** on a later visit's Hypertension Medication tab, a hospital-referral question appeared and Save stayed off; the helper timed out.
- **Wrong conclusion:** Treatment Review is broken.
- **Rule:** the helper says Yes to every question. Answer `missed-doses` and `adverse-events` No by hand, and re-scan the form after each answer.

## Reading a checkbox's state from the wrapper class

- **Symptom:** a check that "Hypertension before pregnancy" was ticked failed, though the screen showed it ticked.
- **Wrong conclusion:** the click missed.
- **Rule:** Medical History's `.ui.checkbox` wrapper carries no `checked` class. Read `qa.state().choices` (`(x) …`).

## Giving `qa.sh record start` a name with the prefix

- **Symptom:** the video came out as `qa-2511-qa-2511-test1-….mp4`.
- **Wrong conclusion:** none; the file had to be renamed.
- **Rule:** the driver adds `qa-<pr>-` itself; pass only `test<n>-<name>`.

## A name regex that ends with `(?!\w)` on a Case Management entry

- **Symptom:** "Buhara TB pane lists X" failed, though the logged entry read "E2ETest Qa2515XThis monthTuberculosis Follow up".
- **Wrong conclusion:** the pane does not list X.
- **Rule:** an entry's `textContent` runs the name straight into the next cell ("…XThis month"). End a name match with `(?!\d)`, as "A substring that also matches longer names" says, not `(?!\w)`.

## A control script that assumes the role an earlier script left

- **Symptom:** the develop control for the CHW's Case Management requests ran as the nurse, and every pane differed from the PR's.
- **Wrong conclusion:** develop's panes differ from the PR's.
- **Rule:** the last PR script signed in the nurse, and the build update kept that session. Start every control script with its own `qa.signIn`, and read `session` in the reply before comparing.

## Opening the CHW Dashboard without server statistics

- **Symptom:** a recorded dashboard row waited 60 s on "CHW SNAPSHOT" with a spinner, leaving a dead video.
- **Wrong conclusion:** the dashboard is broken on this build.
- **Rule:** app-map already says it needs the health centre's statistics. Before recording, run `hedley_stats_calculate_stats_for_health_center(4)`, sync, and reload.

## Clicking a main-menu card by its text

- **Symptom:** `qa.click('PARTICIPANT DIRECTORY')` returned ok and the page stayed on the main menu.
- **Wrong conclusion:** the click navigated; the next step then waits on the wrong page.
- **Rule:** the card's handler is on its icon. Click `.icon-task-participant-directory` (as the helpers click `.icon-task-clinical`), and check the URL before going on.

## A form loop that picks "the first tab not completed"

- **Symptom:** the Medication script saved Fefol twice and MMS twice; the log showed the same tab answered again after its save.
- **Wrong conclusion:** the save did not take, or the app asks again.
- **Rule:** the active tab never carries `completed` (app-map, Controls), and after some saves the app leaves a saved tab active. Track the tabs the script has saved by name, not by class.

## `ddev` run from the scratchpad

- **Symptom:** `ddev mysql < file.sql` failed with `unknown command "mysql" for "ddev"`.
- **Wrong conclusion:** ddev or the database is down.
- **Rule:** ddev finds its project from the working directory. Prefix every ddev call with `cd /var/www/html/ihangane &&`.

## Logging in to Drupal a second time in one driver session

- **Symptom:** a second report recording failed at once: `input[name="name"]` never appeared on `/user/login`.
- **Wrong conclusion:** the admin site is broken.
- **Rule:** the driver keeps the Drupal session. Open `/user/login` and call `h.reports.drupalLogin` only when the name field is visible.

## Waiting for an element that was already showing before the click

- **Symptom:** on develop, a check that the banner came back after a second failed Save read 0, though the video showed it.
- **Wrong conclusion:** the second save did not fail, or the banner went for good.
- **Rule:** the stale banner was still there when `waitFor` ran, so the wait returned at once and the count fell in the Loading moment, when the banner is hidden. When the element can already be there before the action, wait for the change: pause past the request first, or wait for it to go away and then come back.

## Planning a row on the browser Back button

- **Symptom:** the first plan held a hold row for reaching the Relationship page with `page.goBack()`.
- **Wrong conclusion:** the Back route is a user path the change must not alter.
- **Rule:** the user closed B-544 because the tablets have no Back button. Read the backlog item behind a "residual" before planning a row on it, and reach pages only through the app's own arrows and buttons.

## A develop control run in the session that filled the form

- **Symptom:** on develop, a Treatment Review saved Yes / No / No and changed in the same session showed "Why not?", "How many doses?" and the adverse events unanswered, Save off, as the PR should.
- **Wrong conclusion:** develop does not have the defect. After a reload, develop showed 7/7 with Save on and stored `none` / 0 / `none`.
- **Rule:** a page keeps its form, dirty flags included, after a save. For a fix about reopening a saved record, reload the app before reopening, on both builds, as a nurse coming back later would.

## Finding the "How many doses?" select by `select.form-input`

- **Symptom:** `selectOption` on `select.form-input` timed out on the treatment review, leaving a dead 10 s tail and a re-recorded video. `qa.form().selects` was empty too.
- **Wrong conclusion:** the select was not shown.
- **Rule:** `viewCustomSelectListInput` draws a select without the `form-input` class. Use `.ui.form select` and read its `inputValue()`.

## Pressing a disabled Save inside `.actions` (met again)

- **Symptom:** a develop control ended with a 10 s hover timeout on "Save", which was disabled.
- **Wrong conclusion:** none; app-map already says `.actions` takes the pointer from a disabled button.
- **Rule:** before a scripted save, read the button's `active` class and save only when it is there.

## Looking for the Wait task while other Next Steps tasks are open

- **Symptom:** a later-visit borderline reading's Next Steps listed only "Next ANC Visit", on the build that schedules the recheck.
- **Wrong conclusion:** no recheck was scheduled. The toggle check "borderline: Wait offered" would have failed on the PR.
- **Rule:** prenatal Next Steps hides Wait until it is the only open task (`showWaitTask`). Save the other tasks first, or read the labs record's `performed_tests`.

## `completeNextSteps` after earlier hypertension with a higher reading

- **Symptom:** the helper stopped on Medication Distribution, Save disabled, "Methyldopa twice a day" ticked; a `.actions` hover timeout ended the control.
- **Wrong conclusion:** the save is broken.
- **Rule:** at 150 / 95 after earlier hypertension the page recommends a higher dose, and Save stays off until that option (or a reason) is ticked. Tick the option the page names before calling the helper.

## Reading encounter cards by `.card .label`

- **Symptom:** the recurrent page read "To Do (3)" with an empty card list; older scratch scripts had logged "left []" the same way.
- **Wrong conclusion:** the page drew no activities.
- **Rule:** the card label is plain text inside `.card`; read `page.locator('.card').allTextContents()`, and compare its count with the tab header.

## A progress Monitor that matches `consoleErrors`

- **Symptom:** a Monitor on `Error` lines fired once per driver command, since every reply prints `consoleErrors: None`.
- **Wrong conclusion:** the chain was failing.
- **Rule:** for a fixture chain, wait with a capped `until grep -qE 'DONE|^ERROR'` loop instead, and read the summaries after.

## Registering a fixture holds its people for five minutes

- **Symptom:** none here; caught while planning. Registering families opens each person's and relationship page, which asks for those people's data.
- **Wrong conclusion:** only the pages the scenario opens decide what the five-minute forget drops.
- **Rule:** for a scenario about data forgotten five minutes after its page, reload the app after building the fixture (`page.goto('/')` + `reload`), then re-enter the screen. Otherwise every registered person is forgotten together.

## A group form showing its typed value after a download changed the record

- **Symptom:** after a server edit of a weight (9.5 → 9.6) was downloaded, the child's Weight form still showed 9.5; the device record read 9.6.
- **Wrong conclusion:** the download did not reach the session.
- **Rule:** the same pit as "A develop control run in the session that filled the form": a form typed into in this app run keeps that value. Read the device record, or reload and reopen, before judging a downloaded value.

## Re-running a FAIL that the issue settled, not the code

- **Symptom:** a PR came back to QA with no new commits; the developer had changed the issue's criteria so the failed row's behaviour became intended.
- **Wrong conclusion:** re-run the row against the old expectation, or against the old report alone.
- **Rule:** compare the PR's head with the last run's, and the issue's `updatedAt` and text. The new criterion is the oracle: the hold row becomes a fix row, and each new criterion gets its own row.

## Reusing a video name on a re-run

- **Symptom:** the re-run's upload video was about to be recorded as `qa-<pr>-upload-device-status-pr-build.mp4`, the earlier run's file.
- **Wrong conclusion:** the earlier run's videos are only on GitHub now, so local names can be reused.
- **Rule:** the ledger cites local paths. Give every re-run video a new name (`rerun-…`, or the new row number).

## Waiting on a detached chain ends the run

- **Symptom:** the run started a chain as `(./chain.sh > out 2>&1 &)` and ended its turn to wait. Monitors watched it. The harness then sent `[handback-send-enforce] … Call SubagentHandback now`.
- **Wrong conclusion:** the caller ordered a stop. The run killed the chain and handed back `ready` with no PR results (PR #2535, 2026-11-16).
- **Rule:** start every long chain with the Bash tool's `run_in_background: true`; Monitors alone do not keep a run waiting. That message means "your turn ended without a report", not "stop".

## A foreground wait on a background chain (met again)

- **Symptom:** an `until grep … DONE` loop on a `run_in_background` chain's log hit the Bash default 120 s timeout and became a background task of its own.
- **Wrong conclusion:** a capped loop is a safe way to wait.
- **Rule:** the same pit as "Starting a waiter on a background driver run". Once a chain runs with `run_in_background`, start no waiter; end the turn and act on its completion notice.

## Reading a form in the same tick as the click

- **Symptom:** on develop, a counter read straight after switching back to RUTF said 2/9, and one read after the last answer said 9/10 while Save already read active.
- **Wrong conclusion:** the form counts tasks wrongly, or Save turns on early.
- **Rule:** when not recording, `qa.click` does not pause, so the read can come before Elm redraws. Wait about 400 ms before `qa.form()` or a counter read.

## A "not covered" line that states behaviour nobody ran

- **Symptom:** the first posted report said an edit back to RUTF "still brings back the saved water answer", worked out from the code; no scenario ran it.
- **Wrong conclusion:** reading the code is enough for one sentence in the report.
- **Rule:** the report states only what a scenario showed. Name an unrun path as not run, and replace a posted report with `--update` when one slips through.

## Waiting for the prenatal participant page by the woman's name

- **Symptom:** a recorded preparation waited 10 s for `div.page-participant.individual.prenatal` with `hasText` the woman's name, then failed, leaving a dead video.
- **Wrong conclusion:** the page had not opened.
- **Rule:** the prenatal participant page shows only "Select Antenatal Visit" and the buttons, no name. Wait for the page class alone, and tell women apart by the search you came through.

## Tapping CHW Subsequent Antenatal by hand

- **Symptom:** after a scripted tap on Subsequent Antenatal, the back-arrow click timed out: "`<div class="overlay">` intercepts pointer events".
- **Wrong conclusion:** the encounter page hung.
- **Rule:** a CHW visit without nurse visits opens behind a "has not yet been seen at the health center" notice. `startPrenatalEncounter` presses its OK; a hand-written tap must press it too.

## Waiting on a Monitor ends the run (met again)

- **Symptom:** after starting a Monitor for gulp's rebuild, the run ended its turn to wait, and the harness sent `[handback-send-enforce]` (PR #2543).
- **Wrong conclusion:** a Monitor keeps a subagent waiting like a background Bash job does.
- **Rule:** the same pit as "Waiting on a detached chain ends the run". In a subagent, wait for gulp with a capped foreground `until grep -qF … Main.js` loop (under 175 s, repeated), or a `run_in_background` Bash wait, never a Monitor alone.

## Matching encounter card labels with a mixed-case regex

- **Symptom:** a recorded check "Next Steps still To Do" failed, though the logged To Do list read `["NEXT STEPS"]`; test 1 had to be re-recorded on a new fixture (PR #2547).
- **Wrong conclusion:** the PR left Next Steps out of To Do.
- **Rule:** encounter card labels are uppercase in `textContent` itself, not only by CSS. Match card and tab labels with a case-insensitive regex (`/next steps/i`), and read the logged values before trusting a failed check.

## A name regex that ends with `(?!\w)` on a Participant Directory row (met again)

- **Symptom:** two report readings timed out finding `span.patient-record` in the row for "Qa2549Y"; the row's text runs on as "Qa2549YDOB: …" (PR #2549).
- **Wrong conclusion:** the person is not in the directory.
- **Rule:** the same pit as "A name regex that ends with `(?!\w)` on a Case Management entry". End every name match with `(?!\d)`.

## Guessing a reason label from a sibling form

- **Symptom:** a script ticking "Lack of stock" in prenatal Next Steps › Medication Distribution timed out; that form says "Out of Stock" (PR #2549).
- **Wrong conclusion:** the "Why not?" list did not appear.
- **Rule:** the Medication activity and Medication Distribution word their reasons differently. Take labels from the view code or `qa.state().choices`.

## A chain that carries on after a failed test leaves the visit unrecoverable in place

- **Symptom:** after test 5 failed on its Next Steps step, the chain ran the next tests and signed in the CHW, so the resumed script found neither the page nor the woman.
- **Wrong conclusion:** the half-finished visit is lost.
- **Rule:** reopen it as the nurse (`qa.signIn` first) through Subsequent Antenatal, which reopens today's open visit, and record the rest as a continuation video.

## Proving a lab tab is absent with a frame of the tab bar

- **Symptom:** the hold row "blood sugar not offered at the reporting visit" passed on the logged tab list, but the video's frame showed only the first five Laboratory tabs (PR #2551).
- **Wrong conclusion:** the frame is the evidence for the absent tab.
- **Rule:** the Laboratory tab bar scrolls sideways and cuts off at about five tabs. To show an absence on video, scroll the bar to its end (`.link-section` last, `scrollIntoView`) and hold before the frame; otherwise say the list was read from the page.

## Tapping the encounter button as soon as the participant page draws

- **Symptom:** after a reload, `navigateToParticipantPage` then a tap on "NCD Encounter" opened a new, empty encounter instead of the visit already open that day (PR #2555, develop control).
- **Wrong conclusion:** the button reopens today's open visit, so the tap is safe at once.
- **Rule:** the page acts on the encounters it has loaded, and right after a full load it has none (the B-195 lag). Wait about 5 s on the participant page, then check the URL's encounter id. Hide a stray encounter with `field_deleted` 1 and sync.

## A form filler that clicks a checkbox already ticked

- **Symptom:** a Medication Distribution filler at the NCD lab-results phase left Save off; Methyldopa read unticked after the script "ticked" it.
- **Wrong conclusion:** the save is broken, or the option was never offered.
- **Rule:** both phases of an NCD visit share one Medication Distribution record, so the visit's choice opens ticked, and a click unticks it. Tick only boxes whose `input` is not `isChecked()`.

## A filler with a page guard, run from the wrong page

- **Symptom:** a Laboratory filler returned at once, saving nothing; the encounter still showed LABORATORY in To Do.
- **Wrong conclusion:** none here; the log showed no tab answered.
- **Rule:** a script that stops when it is not on the activity page must open that activity itself first. Read the log for each tab's answers before going on.

## Evidence below the fold of a recorded form (met again)

- **Symptom:** the handed-form and accompany questions, unanswered after ANC Yes, sat under the 1024 px frame in test 1's video (PR #2555); only the checks read them.
- **Wrong conclusion:** none; the report says the follow-ups were read from the page.
- **Rule:** the same pit. After an answer that reveals questions, `page.mouse.move(400, 900)` and `wheel(0, 500)` before the shot, as test 2 then did.

## A hold row whose checks pass while its logged state differs

- **Symptom:** test 11 (new registration, village unpicked) passed every check on the PR: the same single "village is a required field" as develop after Save (PR #2556).
- **Wrong conclusion:** the row is "same as develop". The logged select classes showed Village already red before Save on the PR, and not on develop.
- **Rule:** a hold row compares the whole logged state of both builds, not only the checks. Diff the two runs' logs line by line; any extra class or value is the change's doing.

## Expecting a person edit to land on `#person/<uuid>`

- **Symptom:** none here; the develop control showed the URL first. A check written for `#person/<uuid>$` would have failed every PR save.
- **Wrong conclusion:** the save did not go through.
- **Rule:** a saved edit from the Participant Directory lands on `#person/<uuid>/directory`. Run the develop control before writing URL checks.

## Expecting Next Steps to reopen on the tab that sent you away, after a reload

- **Symptom:** a develop control reloaded on the Enroll Newborn form, saved, and timed out waiting for `.form.newborn-enrolment`; Next Steps showed Health Education (PR #2557). The PR's own reload e2e test failed the same way.
- **Wrong conclusion:** the save did not return to Next Steps, or the task is gone.
- **Rule:** a reload resets the Next Steps page, so it opens on its first tab. Open the task's tab by its label before reading it.

## Concatenated body files that declare the same `const`

- **Symptom:** a recorded test chaining three body files failed at once with "Identifier 'mS' has already been declared", leaving a 0.2 s video.
- **Wrong conclusion:** none; but a recording was spent.
- **Rule:** body files that run together in one command share one function scope. Give each file's variables distinct names, or wrap each body in a block.

## Running a `drush scr` script from the scratchpad

- **Symptom:** `ddev drush scr <scratchpad>/lost.php` failed four times with only `exit status 1` (PR #2556 re-test).
- **Wrong conclusion:** the script or the person lookup is broken.
- **Rule:** ddev runs drush in its container, which sees only the project. Copy the script into `client/qa-recordings/.driver/` and pass `/var/www/html/client/qa-recordings/.driver/<file>`.

## Reopening Lab Results through Case Management after its last save

- **Symptom:** a proof-2 script waited 10 s for the woman's ANC Labs entry right after her only Lab Results save, and left a dead video (PR #2559).
- **Wrong conclusion:** the entry or the save was lost.
- **Rule:** a nurse's lab save that completes every performed test closes the entry that day. Read the result back through the visit (participant page → visit → Reports) or the server, not Case Management.

## A setup and a recording chained in one foreground Bash call (met again)

- **Symptom:** register, a 100 s recorded preparation and a 40 s test in one call passed the 120 s limit and moved to the background (PR #2559).
- **Wrong conclusion:** none; its completion notice came, but the same pit as "A long chain of driver commands in one Bash call".
- **Rule:** any chain with a recorded preparation goes in `run_in_background` from the start.

## Dropping a photo the moment its form opens

- **Symptom:** the first `uploadTestPhoto` on a group child's Photo form did not take, and raised "Cannot read properties of null (reading 'files')"; the second drop worked (PR #2565, three fixtures).
- **Wrong conclusion:** the PR's sync change breaks the photo widget.
- **Rule:** the app binds the Dropzone about 500 ms after the form opens (`waitForElement`), the same moment `openActivity` returns. A drop before that lands on the hidden input left by the registration form's Dropzone. Wait a second after opening any photo form.

## A hold counter left from an earlier command

- **Symptom:** "record upload in flight" passed at once, the scenario opened the child page before any upload, and `st.release()` then failed.
- **Wrong conclusion:** the upload was held as planned.
- **Rule:** the same pit as "A global set in an earlier driver command". Reset every counter a scenario checks (`heldCount = 0`) at the top of that scenario.

## Saving a photo at a fast sync speed on an individual visit

- **Symptom:** with `syncSpeed` idle 3000, a develop Nutrition photo reached the server without its image although nothing was held.
- **Wrong conclusion:** the hold row fails, or the photo upload is broken.
- **Rule:** a cycle runs every 3 s, so a save often lands in the gap between the photo and record uploads, which drops the image on every build (B-610's short window). For a photo meant to go up whole, save just after a cycle's statistics GET.

## Blaming the build for a 404 on a new profile photo

- **Symptom:** recorded PR runs showed a 404 for `styles/person-photo/…/<new image>` straight after the sync; unrecorded develop runs did not.
- **Wrong conclusion:** the PR's server change breaks the photo copy.
- **Rule:** a recorded run with develop's server files showed the same 404, and the image loaded moments later. Before calling an error the PR's, rerun with only the suspect half swapped back and the same recording settings.

## Expecting no diagnosis before the woman's own follow-up is answered

- **Symptom:** a check "no HIV diagnosis before answering" failed on row 7, the woman's own lab-tech Positive; `hiv-recurrent` was already stored (PR #2559 re-test).
- **Wrong conclusion:** the PR records a diagnosis from an unanswered question.
- **Rule:** her own Positive result diagnoses HIV by itself, on develop too; only the partner's result waits for the ARV answer. Take each check's expected value from the issue or develop, not by analogy with a sibling test.

## A redirect after `cd` into the main tree

- **Symptom:** server query output (`> server-labs.txt`) landed in the main tree as an untracked file, where the `Stop` hook could pick it up.
- **Wrong conclusion:** the scratchpad holds every file the run writes.
- **Rule:** a relative redirect writes to the current directory. After `cd /var/www/html/ihangane`, give output files their full scratchpad path, and check `git status` before the turn ends.

## Running the post script from the scratchpad

- **Symptom:** `post-qa-report.sh 2570 report.md`, run with the scratchpad as the working directory, failed with "not a git repository" (PR #2570).
- **Wrong conclusion:** the report file or `gh` is broken.
- **Rule:** the script calls `git`. Run it from `/var/www/html/ihangane`, and pass the draft by its full scratchpad path.

## A row whose evidence is stored on a visit no screen in the video shows

- **Symptom:** a lab-history row that stopped after Laboratory passed its checks on visit A's stored diagnoses, but no frame showed them (PR #2570, row 3).
- **Wrong conclusion:** device and server reads stand in for the video.
- **Rule:** a later visit's progress report lists each earlier visit's own diagnoses ("Malaria on 08/11/2026 - no treatment recorded"). Record that report, or the patient record's, as the row's last step.

## Writing an expected count from a guess

- **Symptom:** the first develop check "province list full" expected 6 options and failed on 4 (PR #2571).
- **Wrong conclusion:** none; the run stopped on its own check.
- **Rule:** the local Rwanda province list is the blank option plus three. Read a list's real contents on develop first, then check against that reading.

## Leaving a group page by `.wrap-cards`

- **Symptom:** a loop pressing back "until the main menu" stopped on the session's Activities page, and the next click waited 10 s for Participant Directory (PR #2571).
- **Wrong conclusion:** the back arrow does not reach the menu.
- **Rule:** the Activities page also draws `.wrap-cards`. Stop on `.icon-task-participant-directory` being visible.

## A name regex on a Participant Directory row (met again)

- **Symptom:** `(?!\d|[A-Z])` after "Qa2571PN" matched nothing: the row runs on as "Qa2571PNDOB:" (PR #2571, after-repair video re-recorded).
- **Wrong conclusion:** the person did not download.
- **Rule:** match the row by its name element's exact text, `filter({ has: page.getByText('E2ETest ' + who, { exact: true }) })`.

## Matching Immunization History rows by the vaccine's short name

- **Symptom:** test 1's check "BCG row lists 05/02/2026" failed with `undefined`; the logged rows held the right dates (PR #2585, re-recorded).
- **Wrong conclusion:** the pane does not list the dose.
- **Rule:** the report's rows use full names ("BCG Bacilius Calmette - Guérin Vaccine (BCG)", "Oral Polio Vaccine (OPV)"), unlike the form's tabs ("BCG", "OPV"). Match with `includes('(BCG)')`, or read the logged rows before writing the check.

## A "not covered" line that states behaviour nobody ran (met again)

- **Symptom:** the first posted report said the Child Scorecard tab marked the no-dose child behind every month; only the first child's tab was read (PR #2585).
- **Wrong conclusion:** a reading from one fixture holds for another.
- **Rule:** the same pit. Before posting, tie every sentence to a log line of the fixture it names; replace with `--update` when one slips through.

## Concatenated body files that declare the same `const` (met again)

- **Symptom:** a recorded test chaining the visit body and the correction body failed at once on `nv`, leaving a 0.2 s video (PR #2587).
- **Wrong conclusion:** none; the video was deleted and the test re-run.
- **Rule:** the same pit. Wrap every body file after the first in `{ … }` before chaining it.

## Reading many same-class yes/no answers with `qa.form()`

- **Symptom:** after an ECD fill with the first answer No, `qa.form()` logged a single answer "Yes" (PR #2587).
- **Wrong conclusion:** the No did not take. The ECD questions all share the class `form-input yes-no`, so `qa.form()` keeps only the last one.
- **Rule:** for forms whose questions carry no name class (ECD), read the stored record (`well_child_ecd` `ecd_signs` in `shards`) or the screenshot.

## `h.common.setDate` clicking last month's cell with the same number

- **Symptom:** a develop child entered as 26/09/2024 was stored as 25/09/2024. The September 2024 grid starts on Monday 26 August, and that cell is greyed out (PR #2592).
- **Wrong conclusion:** the form or the save changed the date.
- **Rule:** the helper clicks the first cell showing the day's number. A greyed-out cell from the month before takes no click, so the date stays on the picker's earliest day. Pick the cell after the grid's first "1", and read `.date-input` back before saving.

## Fixture names that start with another fixture's name (met again)

- **Symptom:** a Participants-page card picked by "Qb2592DevFbfMom" opened the card of "Qb2592DevFbfMomB". Adding `$` to the regex then matched nothing, because the cards shorten names (PR #2592).
- **Wrong conclusion:** the first mother has no child in the session.
- **Rule:** the same pit as "A substring that also matches longer names". Give fixtures names that are not the start of another name (`…MomA`, `…MomB`).

## A develop control that writes data a later hold row reads

- **Symptom:** the PR's group search listed a child that develop's search had not, the Child Scorecard child that a develop control registered after that search (PR #2592).
- **Wrong conclusion:** the PR widens the search.
- **Rule:** run every develop hold read before any develop control that registers people, and give each control's people a name the hold rows' search does not match.

## Clicking `button.active` for the Next Steps Referral Save (met again)

- **Symptom:** the first develop fixture timed out after the referral answers, on `button.ui.fluid.primary.button.active` "Save" (PR #2593).
- **Wrong conclusion:** the form was incomplete, though it read 2/2.
- **Rule:** the same pit as "`qa.form()` calls a Save button disabled when it has neither class". Prenatal Next Steps Saves (Referral, Next ANC Visit) carry neither class: click `:not(.disabled)`.

## Taking `.wrap-cards` as the main menu (met again)

- **Symptom:** a registration chain after a lab results read failed at once waiting for `.icon-task-clinical`; the guard "main menu shows" had passed on the prenatal recurrent encounter page (PR #2594). Two dead videos were recorded before the chain stopped.
- **Wrong conclusion:** the page was on the main menu, so registration could start.
- **Rule:** the same pit as "Leaving a group page by `.wrap-cards`": the recurrent encounter page draws it too. Test for `.icon-task-clinical`, and stop a chain on a failed setup before its recording starts.

## Reading a form reopened in the session that typed into it (met again)

- **Symptom:** after the exam changed the hospital answer, the lab results Referral showed the answer typed there earlier (2/2, Save on) while its card read To Do; the exam form showed its own earlier typing, not the stored record (PR #2594).
- **Wrong conclusion:** the PR keeps a taken-back answer in the form.
- **Rule:** the same pit as "A develop control run in the session that filled the form". Judge reopened forms after a reload; plan a reload read for every row that saves one part and reopens another.

## Starting a chain with `&` (met again)

- **Symptom:** a re-run of a recorded chain was started with a trailing `&`, which keeps nothing waiting (PR #2594).
- **Wrong conclusion:** none; a `run_in_background` waiter was started at once.
- **Rule:** the same pit as "Waiting on a detached chain ends the run". Start the chain itself with `run_in_background: true`.

## A `return` in a body file wrapped in `{ … }`

- **Symptom:** a chained command "registered and ran the visit" in 9 s; only the registration had happened (PR #2601).
- **Wrong conclusion:** wrapping each body file in a block keeps them apart, so every file runs.
- **Rule:** a block scopes names, not control flow: a body file's `return` ends the whole command. Keep `return` out of any file that is not last in a chain.

## Counting ticked choices that include the yes/no answer

- **Symptom:** a recorded check "No alone: no reason ticked" failed with 1, though the screen showed no reason ticked; the test needed a continuation video (PR #2601).
- **Wrong conclusion:** the form ticked a reason by itself.
- **Rule:** `qa.state().choices` lists the yes/no radios too, so "(x) No" is one of them. Leave out `(x) Yes` / `(x) No` before counting ticked reasons.

## A chain that writes a mode file only at its end

- **Symptom:** after a chain stopped early, the next run read a mode file the chain never wrote; `cat` failed quietly and the test would have run in its default mode (PR #2601, caught before test 4).
- **Wrong conclusion:** files a chain creates exist once part of it ran.
- **Rule:** write every small setting file before the first command that uses it, at the top of the chain, and check for it after a stopped chain.

## Reading the illness buttons straight after "Record Acute Illness Outcome"

- **Symptom:** the logged outcome-page button read "Subsequent Acute Illness Encounter … Uncomplicated Malaria", the previous view's text, and the click that followed went to the outcome page (PR #2602).
- **Wrong conclusion:** the click opened the outcome page, so the read was right. Elm reuses the button node; a click a moment earlier would have started a subsequent encounter.
- **Rule:** after switching the acute illness participant page's view, wait about a second before reading or clicking `.active-illnesses` buttons, and check the server's encounter count after the run.

## `page.reload()` keeps the page you were on (met again)

- **Symptom:** a reload helper waited 20 s for the Well Child encounter page after a reload on the Birth History form, and the hold script stopped half-way (PR #2603).
- **Wrong conclusion:** a reload returns to the encounter page.
- **Rule:** the same pit. After a reload, wait for the encounter page or the activity page, and press the activity's `.link-back` when it is the activity.

## Calling `completePregnancyDating` without a date

- **Symptom:** the first fixture command failed with "Cannot read properties of undefined (reading 'getUTCFullYear')", leaving the date picker open on the Pregnancy Dating form (PR #2611).
- **Wrong conclusion:** none; the visit already existed, so the fixture was resumed after a reload.
- **Rule:** the helper's second argument, the LMP `Date`, is required. Read a helper's signature before its first call, as SKILL.md says; `new Date(Date.now() - 140 * 864e5)` gives 20 weeks.

## A preparation caption that speaks for fixtures it did not record

- **Symptom:** the posted caption said tests 3, 4, 7 and 8 start from a visit with Pregnancy Dating saved; only the recorded woman's visit had it (PR #2611, caption patched).
- **Wrong conclusion:** fixtures of one shape were all built by the recorded steps.
- **Rule:** the same pit as "A \"not covered\" line that states behaviour nobody ran". When one preparation video stands for several women, say what the others skipped.

## Reloading the app while a long visit is still uploading

- **Symptom:** after a 30-record visit, `page.goto('/')` then `page.reload()` a second later; the server logged two successful uploads of 33 changes, then HTTP 500 "UUID … is already used on node" on every later upload (PR #2619, develop control).
- **Wrong conclusion:** the build under test broke sync. The script's own double load sent the batch twice, and the server kept both copies.
- **Rule:** before any `goto('/')` + `reload`, run `syncAndWait` and confirm Remaining for Upload: 0. If it happens, read the unsent save from `dbSync.shardChanges`, start a fresh device, and report the doubled nodes; they cannot be deleted without super user mode.

## Evidence below the fold of a recorded form (met a third time)

- **Symptom:** the first test 2 video on PR #2619 ended its scroll 250 px short of the newly asked ultrasound question; the fixture was registered and recorded again.
- **Wrong conclusion:** none; the screenshot was looked at before the next row.
- **Rule:** a two-place prenatal Referral needs about 1000 px of wheel to show the second question; one place needs about 420. Look at the develop control's screenshot to set the scroll before recording.

## A foreground Bash call longer than three minutes (met again)

- **Symptom:** a recorded 186 s preparation visit was moved to the background although the call's timeout was set to 590 s.
- **Wrong conclusion:** a longer `timeout` keeps a call in the foreground.
- **Rule:** the same pit as "A long chain of driver commands in one Bash call". A full first antenatal visit recorded takes about 190 s: start it with `run_in_background`, and keep the upload step in a separate call.

## `qa.fill` on a `.form-input` wrapper

- **Symptom:** `qa.fill('.form-input.measurement.hemoglobin-count', '12')` failed at once: "Element is not an <input>" (PR #2620, develop control).
- **Wrong conclusion:** none; but `qa.state().fields` lists the wrapper's class, which reads like the input's.
- **Rule:** measurement fields are a `div.form-input` around the input. Fill `.form-input.measurement.<name> input`.

## Calling a row "fix" before develop has shown the defect on that path

- **Symptom:** a row for an earlier visit's result arriving by download was planned as a fix row; develop left the page alone (PR #2620).
- **Wrong conclusion:** every route into the changed handler shows the issue's defect.
- **Rule:** name a row's kind after its develop control. When develop already behaves, the row is a hold row, and the report says so.

## Planning an "urgent result" row from a backlog note

- **Symptom:** Hemoglobin 6 entered from labs history raised no prompt and no Next Steps on either build; it only stored `severe-anemia` (PR #2620).
- **Wrong conclusion:** any diagnosing result exercises the urgent-prompt path a backlog item describes.
- **Rule:** find which result brings the prompt on develop before promising the row; otherwise list the path as not reached.

## Comparing request counts of a recorded run with an unrecorded one

- **Symptom:** a page that keeps syncing sent 8 / 8 / 7 requests in 20 s on develop and 7 / 7 / 6 with the PR (PR #2621, rows 10 and 11).
- **Wrong conclusion:** the PR slows the cycle. The develop run was unrecorded; recorded with the same on-screen counter, develop also gave 7 / 7 / 6.
- **Rule:** a hold row whose oracle is a request count runs both builds with the same recording and overlay settings. Compare the order of requests first; a count over a fixed window moves by one cycle.

## A server "touch" that makes no new revision

- **Symptom:** a general download held in flight came back empty: an `entity_metadata_wrapper` save of a nurse with no changed field left `vid` and `base_revision` as they were (PR #2621, develop control).
- **Wrong conclusion:** the reply was not saved on the device.
- **Rule:** a wrapper save makes a revision only when a field changes. To give a general node a new revision, `node_load`, set `$node->revision = TRUE`, `node_save`; print the `vid` and check it moved.

## Taking `syncAndWait`'s page for Device Status

- **Symptom:** a read of Nyange's "Remaining for Upload" straight after `h.common.syncAndWait` timed out on `.health-center` (PR #2623).
- **Wrong conclusion:** the sync page is still open after the helper.
- **Rule:** the helper ends with `page.goBack()`. To read the counters, press `span.sync-icon` yourself, poll `.sync-status` until Success with both counters 0, and stay on the page.

## Probing a device route the server does not accept

- **Symptom:** a `PATCH {deleted: true}` sent to `/sw/nodes/photo/<uuid>` was queued, marked the local record deleted, and never uploaded; Device Status still read "Remaining for Upload: 0" (PR #2623).
- **Wrong conclusion:** a hand-queued change shows what "a deletion from a device" does.
- **Rule:** the tablet has no screen that deletes a measurement, and `HedleyRestfulSync` lists `deleted` among the fields it ignores. Read the upload handler before planning a device row; remove a hand-made `shardChanges` row and restore the `shards` record before going on.

## Expecting the uploaded photo to keep its file name

- **Symptom:** images dropped as `NUT.jpg`, `WC.jpg` reached the server as `image-<digits>.jpg` (PR #2623).
- **Wrong conclusion:** photos can be told apart on the server by the name given to the Dropzone.
- **Rule:** tell them apart by fid: read the measurement's fid after each upload. Give each visit a different picture (ImageMagick `convert -size 400x500 xc:<colour> -annotate 0 <label>`) so the video shows which one the person holds.

## A summary printer that hides a failed command from `&&`

- **Symptom:** a chain `run.sh a && person.sh … && run.sh b` carried on after step a failed its check; the server edit and step b ran on a fixture that was not held (PR #2630, develop control).
- **Wrong conclusion:** `&&` stops the chain on a failed driver command.
- **Rule:** the same pit as "A shell loop of recordings that carries on after a failed setup". A wrapper that prints the reply must exit non-zero when `ok` is false; test that once before chaining on it.

## Holding a device answer by tagging the request at `open`

- **Symptom:** a page hook meant to hold the residents answer saw the request and held nothing (PR #2630).
- **Wrong conclusion:** the request does not go through `XMLHttpRequest`.
- **Rule:** Elm adds its `load` listener before it calls `open`, so the URL is not known when the listener is added. Wrap every `load` listener and decide at the event (app-map, Device, sync and local data).

## Opening the CHW Dashboard without server statistics (met again)

- **Symptom:** the first PR prelude waited 60 s on the Dashboard's spinner after the build switch's fresh pairing (PR #2630).
- **Wrong conclusion:** none; app-map says a fresh pairing has no statistics once new records reached the server.
- **Rule:** after every `qa.freshDevice()` in a run that reads the Dashboard, recalculate the statistics and sync before the first prelude.

## A "before" value read off video

- **Symptom:** tests 1 and 2 read the pane count and "MTD out" before the registration in an unrecorded prelude, so their videos show only the value after (PR #2630).
- **Wrong conclusion:** a passing before / after check makes the video show the change.
- **Rule:** when a row's evidence is a number that moves, start the recording with a read of the page before the change, as tests 4 to 8 did. Register the person first, off video, when the build under test lets that be done without moving the number.

## Planning a deletion row on a person with visits

- **Symptom:** `field_deleted` 1 on a child with a nutrition visit was refused: "Person got measurements. Can not be marked as Deleted." (PR #2630, develop control).
- **Wrong conclusion:** any person can be deleted on the server for a fixture.
- **Rule:** use a person with no measurements (a registration alone), and pick a screen that shows such a person, such as the Education Session list.

## Guessing an activity card's icon from its label

- **Symptom:** `openCard('medical-history')` timed out on the NCD encounter page; the card reads MEDICAL HISTORY (PR #2631).
- **Wrong conclusion:** the activity was missing, or its save had not returned to the encounter.
- **Rule:** the icon is `icon-task-history`. Take a card's icon from the helper that opens it (`openActivity(page, 'ncd', 'history')`), not from its label.

## Restoring the main tree before every caller has its row

- **Symptom:** after the driver was stopped and the PR's files restored, the caller list showed one screen no row had reached (the later NCD visit's own Outside Care activity); a second overlay, rebuild and fresh pairing followed (PR #2631).
- **Wrong conclusion:** the plan table covers the callers because every row passed.
- **Rule:** before stopping the driver, read Step 1's caller list line by line against the rows run; each view that calls a changed function needs a row or a line saying which row stands in.

## One recording per driver command makes many small videos

- **Symptom:** tests that save, reload and change an answer came out as two or three files each: 36 parts for 18 rows (PR #2631).
- **Wrong conclusion:** each part must be attached as it is.
- **Rule:** join a row's parts in order with `ffmpeg -f concat -safe 0 -i list.txt -c copy` (same encoder, so no re-encode), attach one video per row, and keep the parts in `client/qa-recordings/<pr>/parts/`.

## Reading a Patient Record's charts before the measurements load

- **Symptom:** a develop read of a 34-month child's Patient Record, 1.5 s after the page drew, held four charts and no dots; the same child's visit report had them (PR #2637).
- **Wrong conclusion:** the record shows no measurements, or the two routes draw different charts.
- **Rule:** the gridlines draw at once and the child's dots seconds later. Wait for a `circle` without a class before reading a chart, on both builds, or an identity check compares empty charts.

## A 5th-birthday dot as the develop control for the over-5 charts

- **Symptom:** none here; caught while planning (PR #2637). On develop a 60-month point is drawn on the chart's left edge, where the "5" line also is.
- **Wrong conclusion:** the issue's first-line case shows the defect on develop.
- **Rule:** a value outside a chart's range is drawn on its edge (app-map), so an edge case can look right on the broken build. Take the control from an age inside the range (the 6th birthday), and keep the edge as a boundary row.

## `syncAndWait` on an upload that is meant to fail

- **Symptom:** a develop control whose upload the server refuses (HTTP 500) sat in `syncAndWait` for its full 300 s and the Bash call moved to the background (PR #2644).
- **Wrong conclusion:** a try / catch around the helper makes a failing sync cheap.
- **Rule:** for a control expected to fail, press `span.sync-icon` yourself, poll Nyange's `.sync-status` for about 20 s, and read the watchdog (`type = 'restful'`) for the reason.

## A PR fixture named like its develop control

- **Symptom:** test 2's video opened the edit form of the same-named person registered for the develop control; both were listed as "Spouse Emoji" (PR #2644).
- **Wrong conclusion:** the first row with the expected name is the test's person.
- **Rule:** when control and test store the same name, hide the control's person first (`field_deleted` 1, no measurements) or check the opened URL holds the test's uuid before reading.

## A runner that carries on when a body file is missing

- **Symptom:** a recorded preparation was given a file name that did not exist; `cat` complained, the rest ran from the wrong page and left a dead 10 s video (PR #2644).
- **Wrong conclusion:** none; the video was deleted and the run repeated.
- **Rule:** make the runner script exit before recording when any body file is missing (`[ -f "$f" ] || exit 2`).


## Report dates set by the helper, never read back

- **Symptom:** a hold row's Demographics and Completion texts differed between develop and the PR only in the date lines: "01/01/2018" for 2026, "25/11/2026" for the 30th (PR #2646).
- **Wrong conclusion:** the PR changes the report, or the two runs used the same range.
- **Rule:** `h.reports.setDateRange` and `setCompletionDateRange` sometimes miss the year or the day. Set each date with a 400 ms pause after year, month and day, read the input's text back, and retry until it shows the date wanted.

## Cutting a reply in two before checking it holds records

- **Symptom:** a Scoreboard "second batch fails" control stayed on PENDING; the route handler had thrown on an empty `batch` (PR #2646).
- **Wrong conclusion:** develop never reaches IN PROCESS on the Scoreboard.
- **Rule:** read the real reply first. The local Scoreboard has no records until the NCDA data script runs (app-map), and its records carry no `id`. Log every error a route handler catches, and read that log before the page.

## A new comparison check first run inside a recording

- **Symptom:** test 1's video stopped before the charts were shown: a check written for "same curve as develop" failed because the PR's 0-5 curves hold one more day (1827 points). The failed reply also carried no value to study (PR #2648).
- **Wrong conclusion:** the PR changes the reference curves wrongly.
- **Rule:** run a test's read and checks once unrecorded before recording it, and put the pointing and screenshots before the checks that only compare numbers. A changed range constant changes the curves' point count too.

## Editing a body file with `sed` just before a recorded run

- **Symptom:** two recordings of 0.2 s, "missing ) after argument list": a `sed` rewrite of a check's label dropped the backslash before an apostrophe (PR #2648).
- **Wrong conclusion:** none; the videos were deleted and the run repeated.
- **Rule:** after any scripted edit of a body file, compile the chain once (`new AsyncFunction('page','h','qa', source)` in node) before starting a recording.

## Ending the turn on a `run_in_background` chain (met again)

- **Symptom:** the run ended its turn to wait for a background fixture chain, and stopped; the loop had to restart it (PR #2648).
- **Wrong conclusion:** a `run_in_background` Bash job keeps a subagent's run alive until its notice.
- **Rule:** in a watch-mode subagent never end the turn while anything is building. Start the chain in the background, then wait in the foreground with loops capped under 175 s (`for i in $(seq 1 34); do grep -q DONE out && break; sleep 5; done`), repeated.

## A hold row planned on a path the PR changes on purpose

- **Symptom:** "No then Yes still clears, as today" was first planned as a hold row; develop brought the follow-up back as Yes and the PR as unanswered (PR #2660).
- **Wrong conclusion:** the difference is a FAIL, or the row is "same as develop".
- **Rule:** before naming a row hold, read the diff's own comments and tests for that path. Where they state the new value, the row is a boundary row with that statement as its oracle, and the report names develop's value beside it.

## Evidence below the fold of a recorded form (met a fourth time)

- **Symptom:** test 8's video showed the 2/4 counter, but the unanswered follow-up question sat under the 13 diagnosis boxes; a `down(400)` repeated after each tap had also scrolled the first question off the top in test 1 (PR #2660).
- **Wrong conclusion:** none; the report says the answer was read from the page.
- **Rule:** the same pit. On Outside Care, 400 px shows all five questions from the form's top; scroll once per page draw, not once per tap, and scroll before the shot that proves a question below the diagnoses.

## Reading a CSV export of two builds within a minute

- **Symptom:** straight after the switch back to develop, `fetch('/admin/content/childs/csv')` returned the PR's 169 lines, without the deleted child (PR #2662).
- **Wrong conclusion:** develop leaves deleted people out of the CSV too, or the module was not restored.
- **Rule:** the views CSV answers with `Cache-Control: max-age=60`, so the browser hands back the other build's file. Fetch with `cache: 'no-store'` (a download by click is not cached), and check `function_exists` of a PR function after each `cc all`.

## Downloading an admin CSV after filtering the list

- **Symptom:** test 1's recorded check "CSV has the sibling" failed: the file held only the header (PR #2662).
- **Wrong conclusion:** the PR empties the export.
- **Rule:** the CSV link carries the list's filter, and a name filter gives an empty Children / Mothers CSV on develop too. Download from the unfiltered list, then filter. The same pit as "A new comparison check first run inside a recording".

## A runner that deletes the video of a failed run

- **Symptom:** a good 72 s restore video was removed because the last check expected ten measurements when only one of two deleted ones had been restored (PR #2662).
- **Wrong conclusion:** a failed check means the video is worthless.
- **Rule:** keep the video and judge after reading the log. Write each expected value from the state the script itself leaves, not from the first baseline.

## Comparing a downloaded CSV with a fetched one

- **Symptom:** "Groups CSV same as develop" failed on identical data (PR #2662).
- **Wrong conclusion:** the PR changes the Groups export.
- **Rule:** the file starts with a byte-order mark; `fetch().text()` drops it, a file read keeps it. Strip `\uFEFF` before comparing.

## Following the admin lists' pager until it has no "next"

- **Symptom:** a snapshot of every admin list took 196 s and asked for 200 pages of each (PR #2662).
- **Wrong conclusion:** the lists are that long.
- **Rule:** the lite pager shows "next" on every page. Stop on a page with no rows, or whose first row repeats.

## A request rewrite cleared only after the step that can throw

- **Symptom:** the first recorded sync on the PR was refused with 400 "Could not find UUID": the upload rewrite of an earlier develop control was still on, because that command had failed before its last line cleared it (PR #2666).
- **Wrong conclusion:** the PR refuses the stuck tablet's upload.
- **Rule:** set a route rewrite or hold in `try` and clear it in `finally`. Log whether one is active at the top of every command, and read that line before a recording.

## A PR fixture named like its develop control (met again)

- **Symptom:** test 5 registered the same names as its develop oracle; the directory search then opened develop's person, and the uuid guard stopped the recording (PR #2666).
- **Wrong conclusion:** none; the plan already said to hide develop's copy, but the step was left for "before the re-pair".
- **Rule:** hide a develop fixture (`field_deleted` 1, sync) as soon as its record is dumped, before the PR registers its twin. A hold row needs the same typed values, so the names cannot differ.

## Reading Device Status the moment it opens after an earlier error

- **Symptom:** a sync waiter returned "Status: Error" at once with no upload sent: the text was left from the round before (PR #2666).
- **Wrong conclusion:** this round was refused too.
- **Rule:** count the upload replies before pressing sync and wait until one more arrives when the queue is not empty; only then read the status. "Try syncing with backend" is disabled while a round runs.

## Expecting an upload to wait for the next sync press after leaving the app

- **Symptom:** test 10's last check found no upload reply: coming back from an admin page reloaded the app, whose start-up round had already sent the record (PR #2666).
- **Wrong conclusion:** the record did not upload.
- **Rule:** a load of the app starts a sync round. After `page.goto` back to the app, prove the upload by the empty queue and the server record, not by a reply to your own press.

## `completeReceiveStock` on a database with stock consumption

- **Symptom:** the helper timed out waiting for `.signature img`; the signature canvas was 300×150 and took no ink (PR #2666).
- **Wrong conclusion:** the driver cannot draw, or the helper's coordinates are off.
- **Rule:** typing the quantity adds "Months of Stock" when the centre has a consumption average, and the canvas is replaced without its pad. Draw and Accept the signature before filling the quantity.

## Expecting month details rows in the order they were saved

- **Symptom:** the after-re-pair check on the receipts' batch numbers failed in its unrecorded try: a new device lists same-day rows in another order (PR #2666).
- **Wrong conclusion:** a receipt is missing or changed.
- **Rule:** compare same-day stock rows as a sorted set, and find a row by its batch and quantity, never by position.

## A hold control run at a fast sync speed, seconds after an upload

- **Symptom:** develop's plain "duplicate ID shows the warning" control registered the duplicate with no warning (PR #2668).
- **Wrong conclusion:** develop never warns, or the fixture's ID was not stored.
- **Rule:** with `syncSpeed` idle 3000 the person just registered uploads and comes back as a download within seconds, which is the defect's own trigger. Before a hold control a sync can disturb, wait for the queue to empty plus 20 s, or set the default speed back.

## A rehearsal that leaves its answer in the app's memory

- **Symptom:** the recorded run of a row sent no national ID check for the typed digits; the rehearsal a minute earlier had typed the same ID (PR #2668).
- **Wrong conclusion:** the build stopped checking the ID.
- **Rule:** `page.goto('…/#')` only changes the hash, so data the app loaded stays for five minutes. After an unrecorded try, `page.goto('/')` and `page.reload()` before recording the same scenario, and install page hooks after that.

## Reading the ledger and the shots folder whole

- **Symptom:** `verified.md` passed the read limit, and a plain listing of `.driver/shots/` printed 300 lines from earlier runs (PR #2674).
- **Wrong conclusion:** none; but both cost the run's working room.
- **Rule:** grep the ledger for the feature's words and the issue and PR numbers. List shots by today's prefix (`ls shots/ | grep "^$(date -u +%Y%m%d)"`).

## One scenario file for both builds, with the PR's answers written in

- **Symptom:** none here; caught while writing (PR #2674). After "No then Yes", develop's form is already complete, so a script that then answers the follow-up would hide what develop saves.
- **Wrong conclusion:** the same taps on both builds make a fair control.
- **Rule:** where the PR leaves a question unanswered, branch on the form's Save state: save it as it stands when Save is on (develop), answer it only when Save is off.

## A `return` in a body file that is not last (met again, twice)

- **Symptom:** a popup stayed open after a fixture chain, and a recorded test stopped after its first part, leaving a short video to delete (PR #2675).
- **Wrong conclusion:** the later files ran. Two body files ended with `return`, so the files chained after them never ran.
- **Rule:** the same pit as "A `return` in a body file wrapped in `{ … }`". Before every chain, `grep -c '^return' <files>`; only the last file may hold one.

## Finding a child's device record by a name that starts its mother's

- **Symptom:** a group child's device rows read empty although its Nutrition save had gone out (PR #2675, develop control).
- **Wrong conclusion:** the save stored nothing.
- **Rule:** a `shards` search with `label.includes('<child>')` can pick the mother "<child>Mom" first. Match the person's label exactly (`'E2ETest ' + name`).

## Comparing only stored values in a hold row about rewrites

- **Symptom:** none; caught by the save count. After a weight edit both builds stored the same copies, but the PR saved the follow-up twice (PR #2675, test 2).
- **Wrong conclusion:** equal stored records mean "same as develop".
- **Rule:** when a diff changes when records are re-saved, log every non-GET `/sw/nodes/` request per step (`context.on('request')`, with its body) on both builds, and compare the counts.

## Giving the Well Child helper a "None" sign

- **Symptom:** `completeNutritionAssessment(page, { nutritionSigns: ['None'] })` timed out on a checkbox labelled "None", leaving a half-done visit (PR #2675 re-test, develop control).
- **Wrong conclusion:** none; the individual helper takes `['None']`, so the option looked shared.
- **Rule:** for "None of These" the Well Child helper wants `nutritionSigns: []`; the group form's label is "None of these". Read each host's helper before reusing a config.

## Comparing national ID check counts between rows run in a different order

- **Symptom:** a hold row sent one ID check on develop and three with the PR, on the same shape of fixture (PR #2682, row 3).
- **Wrong conclusion:** the PR sends more checks.
- **Rule:** a registration in the row before brings a person down by sync, and the page then checks each digit from the 14th again. On develop the rows before had cancelled. Compare counts only between rows with the same history, or repeat the row with nothing saved before it.

## Taking a Burundi-only defect as unreachable on the Rwanda site

- **Symptom:** none; caught while planning (PR #2682). The defect needs an ID that only starts another, which Rwanda's 16-digit box cannot type.
- **Wrong conclusion:** the whole run is blocked without the Burundi site.
- **Rule:** when the changed code reads stored data, build the odd value on the stored side (app-map, Registration). Report what only the other site's form can type as not run, by name.

## The Participant Directory's last search fires again when the directory opens

- **Symptom:** a check that registering with no ID sent no ID check failed: one check had gone out, for `qa2689cap` (PR #2689, develop control).
- **Wrong conclusion:** the empty-ID form sends a check.
- **Rule:** the directory keeps its last search, and asks the device for it again once the answer has been forgotten. Start counting a form's ID checks after the form has opened, not before the directory.

## A reader body run from the wrong page (met again)

- **Symptom:** a Participant Directory ID search read failed at once on the search-by radio; the driver was still on the registration form (PR #2689 re-test).
- **Wrong conclusion:** none; nothing was written, and the read was run again.
- **Rule:** the same pit as "A filler with a page guard, run from the wrong page". A read helper that assumes a page starts by opening it (`L.toDirectory()` before `L.searchById`).

## Guessing node type names on the device (met again)

- **Symptom:** a device read of a group child's Next Steps rows came back empty after the referral had been saved (PR #2696, develop control).
- **Wrong conclusion:** the save stored nothing on the device.
- **Rule:** the same pit as "Guessing node type names in a backend query". Group Next Steps types are `group_send_to_hc` and `group_health_education`, beside `contributing_factors` and `follow_up`. Take the type from the logged save request.

## Chart checks that pass on a chart drawn wrong

- **Symptom:** every check on the Healthy Start weight gain chart passed (zone edges, points, table), and the screenshot showed the plot black from week 0 to the booking week (PR #2698).
- **Wrong conclusion:** the geometry matching the issue makes the chart verified.
- **Rule:** checks prove only the numbers they read. Look at every chart screenshot from both builds side by side. A change to which area a zone covers can leave part of the plot uncovered.

## Recording a preparation with a helper that also registers

- **Symptom:** prep1's video opened on the registration form; `createAdultFemaleAndStartEncounter` registers and starts the visit in one call (PR #2698).
- **Wrong conclusion:** a prenatal fixture needs that helper, so registration has to be on video.
- **Rule:** register off video with `h.common.registerAdult(page, 'Antenatal Care', 'prenatal', …)`, which stops on the participant page. Then record from `h.prenatal.startPrenatalEncounter`.

## A recorded script started from the page the last read left

- **Symptom:** a recorded control waited 30 s for the main menu while the driver was still on the progress report, leaving a dead video (PR #2698).
- **Wrong conclusion:** the earlier command ended on the main menu.
- **Rule:** the same pit as "A filler with a page guard, run from the wrong page". Start every recorded run with an unrecorded "back to the main menu" command, and check its `ok` first.

## Parking the pointer on a chart

- **Symptom:** an unrecorded chart screenshot had the e2e cursor's red marker over today's point at (20 w, 3.5 kg), hiding its position (PR #2698 re-test).
- **Wrong conclusion:** the red circle is a point drawn red by the chart.
- **Rule:** before a chart frame or shot, move the mouse outside the plot (`page.mouse.move(790, 230)`); the cursor marker stays where the last move left it.

## One video frame of a button changing state

- **Symptom:** a frame of the PR's video showed a dark blue Save under the pointer on an untouched Contributing Factors tab (0/1), straight after Enter saved the referral (PR #2696 re-test).
- **Wrong conclusion:** the greyed Save shows as active. Polling the page every 100 ms showed it grey from the second reading; the frame caught Semantic's 0.1 s colour transition.
- **Rule:** before calling a look wrong from one frame, poll the element's class and computed colour after the same step, or sample the pixel across frames (`ffmpeg … crop=2:2:x:y,scale=1:1 -f rawvideo`).

## A duplicate-village control at a lived-in address

- **Symptom:** none; caught while planning (PR #2699). The first idea was a develop twin of Akanduga, whose new CHW group would have enrolled Akanduga's 45 residents.
- **Wrong conclusion:** a develop control that creates a duplicate is harmless, since QA data stays anyway.
- **Rule:** every new village gets a CHW group of its residents. Build village fixtures at listed addresses nobody lives at (app-map, Admin content lists).

## Grepping `qa.sh frame` output for a quoted path

- **Symptom:** a loop extracting five frames stopped with exit 1 and printed nothing (PR #2699).
- **Wrong conclusion:** the frames were not written.
- **Rule:** `qa.sh frame` prints the bare PNG path, not JSON. Read its output as it is.

## A redirect after `cd` into the main tree (met again)

- **Symptom:** a heredoc `cat > scenario.js` in a call that had moved to the main tree wrote the file there; the runner then reported it missing (PR #2705).
- **Wrong conclusion:** the write had failed.
- **Rule:** the same pit. In every heredoc, give the target as `$D/<file>` with the scratchpad path, and run `git status --short` after any call that writes files.

## Guessing a main-menu card's icon from its label (met again)

- **Symptom:** a click on `.icon-task-dashboard` timed out on the main menu (PR #2706).
- **Wrong conclusion:** none; the menu listed DASHBOARDS, so the card was there.
- **Rule:** the same pit as "Guessing an activity card's icon from its label". Main-menu icons are in `Pages/PinCode/View.elm` `viewCard`: the Dashboards card is `.icon-task-dashboards`.

## A recording whose evidence depends on a shifted tablet date

- **Symptom:** test 5's first video showed the same table twice after reloads; nothing on screen said the page clock read 1 and 31 December (PR #2706, re-recorded).
- **Wrong conclusion:** the checks on the logged page date make the video the evidence.
- **Rule:** when a row's point is the date the tablet runs on, put that date on screen: a fixed `div` appended to `document.documentElement` after the page opens ("Tablet date: 2026-12-31").

## Expecting a fixture's count change to show on a chart drawn to its tallest bar

- **Symptom:** the first plan dropped the monthly-chart row: with FBF data only in November, the November bar is always the full height (PR #2706).
- **Wrong conclusion:** a denominator change cannot be seen on the charts locally.
- **Rule:** the axis is 1.2 × the largest value, so a change shows in the axis labels and in every other bar's height. Compare the tabs where another month has a bar (MUAC: December) and read rect heights against `340 × value / (1.2 × max)`.

## A `drush scr` argument with a space in it

- **Symptom:** a recorded step setting `14675=2026-11-30 00:00:00` failed with "Missing bundle property"; the first half had already saved a date (PR #2708), and the video was thrown away.
- **Wrong conclusion:** the script got one argument per pair.
- **Rule:** `execSync` passes the line to a shell, so a space splits the value. Write values without spaces (`2026-11-30T00:00:00`, replaced in the PHP), and read the server rows after any failed edit.

## A fix row whose PR side shows "no change"

- **Symptom:** the PR's video of tests 1–4 showed the November cards the same before and after the server edit, which is the expected result (PR #2708).
- **Wrong conclusion:** the video proves the edit reached the tablet. An edit that never arrived looks the same.
- **Rule:** when the PR's value must not move, put the tablet's stored record on screen after the sync (a fixed `div` with the `shards` values), and keep the develop run, where the value does move.

## Counting a Dashboard figure in a village with history

- **Symptom:** none here; caught while planning (PR #2708). Akanduga's figures hold dozens of earlier runs' follow-ups, so a count of 12 cannot say which child it holds.
- **Wrong conclusion:** a before/after difference on a busy village attributes each fixture.
- **Rule:** give the CHW an empty village of the same centre (app-map, Dashboards) so each figure counts only the run's people, and keep the busy village for hold rows.

## `navigateToParticipantPage` from an open encounter page (met again)

- **Symptom:** a prelude run from the acute illness encounter page failed at once waiting for `.icon-task-clinical` (PR #2714).
- **Wrong conclusion:** none; nothing was written, and the prelude was run again from the main menu.
- **Rule:** the same pit as "Taking `.wrap-cards` as the main menu": the helper skips its own `goto('/')` when `.wrap-cards` shows, and the encounter page draws it. Go to `#` and wait for `.icon-task-clinical` first.

## Expecting an older child's first visit to go the way an infant's does

- **Symptom:** a recorded 6-year-old's cold-and-cough visit waited 10 s for Next Steps that never came; the dead tail was trimmed and the end recorded as a second part (PR #2714).
- **Wrong conclusion:** the visit was stuck. Under 5, Simple Cold and Cough brings Next Steps; at 6 it brings none, as for an adult.
- **Rule:** the same pit as "Assuming a child's first visit goes the way an adult's does", the other way round. Dry-run each age's visit once, unrecorded, before recording it.

## A chart oracle that expects NaN where develop draws half-height bars

- **Symptom:** the develop control for Sorwathe failed every bar: the oracle expected NaN heights, and develop drew every bar at 170 px with no y labels (PR #2716).
- **Wrong conclusion:** none; the oracle was narrowed before anything was reported.
- **Rule:** when every value is NaN or infinite, the chart's scale is too, and the browser's drawing is not what the arithmetic predicts. Check develop bar by bar only on tabs with a finite scale; log the rest.

## An overlay that prints values derived from an infinite scale

- **Symptom:** a recorded develop overlay said "Dec Infinity/Infinity" for bars drawn at 10% and 20% (PR #2716).
- **Wrong conclusion:** none; the video was deleted and recorded again.
- **Rule:** derive shown percentages from what the screen holds (the top y label and its position), never from the oracle's maximum. Look at the first recorded frame before recording the next test.

## `qa.click` given a selector as a string

- **Symptom:** `qa.click('#pending-tab')` waited 10 s: "waiting for getByText('#pending-tab')" (PR #2723, develop control).
- **Wrong conclusion:** the tab was not drawn.
- **Rule:** a string is text to look for on screen. Pass a selector as `page.locator('#pending-tab')`.

## A "gone from the list" recording that ends at the top of the list

- **Symptom:** the first develop controls ended on the NCD Labs pane's first eight entries; twelve were listed, and a present entry would also have been out of view (PR #2723, re-recorded).
- **Wrong conclusion:** the passing count makes the video show the absence.
- **Rule:** the same pit as "Ending a recording on a long Case Management list", for an absent entry: scroll slowly to the end of the list before the recording stops.

## Planning a later NCD visit on the test of the first

- **Symptom:** the second visit's Laboratory had no Creatinine tab, so nothing was sent and the pane listed nobody (PR #2723, develop control).
- **Wrong conclusion:** the filler skipped the tab, or the entry was lost.
- **Rule:** creatinine, liver function and lipid panel are asked once in 12 months (`recurrentTestRequired`). Use the urine dipstick for a second renal result, and compare the logged tab list with the order.

## Pairing a fresh tablet right after gulp has rebuilt

- **Symptom:** "main menu not reached", with 404 on `/sw/config/device` and `/sw/nodes/village`; every later scenario in the chain failed too (PR #2724).
- **Wrong conclusion:** the PR's build is broken.
- **Rule:** the page ran without its service worker. Pair again and check the session before chaining scenarios, and make the chain stop at the first failure.

## Waiting for sync on the word "Success"

- **Symptom:** Device Status said Success with 0 left to upload while the last save was not sent yet (PR #2724).
- **Wrong conclusion:** the server closed, or did not close, the follow-up.
- **Rule:** Success can be from the cycle before. Also wait until `nodeChanges` and `shardChanges` in IndexedDB are empty, then read the server.

## Dashboard cards missing on a newly paired tablet

- **Symptom:** "CHW SNAPSHOT" opened with no cards for 60 seconds on a fresh profile (PR #2724, on develop).
- **Wrong conclusion:** the page fails on that build.
- **Rule:** the tablet has no statistics yet. Run `hedley_stats_calculate_stats_for_health_center(4)` after pairing, then sync.

## One dashboard reading that does not repeat

- **Symptom:** the Acute Illness card showed 5 once and 6 on every later reading of the same data (PR #2724).
- **Wrong conclusion:** either a defect, or nothing.
- **Rule:** list the records that should count from IndexedDB, repeat the steps that came before, read the card on both builds with the same data, and report the odd reading.

## A fixture that changes between recorded rows, left unexplained

- **Symptom:** a malaria entry the report called "open and listed" was gone from the next rows' videos and back in a later one; the review sent the report back (PR #2724).
- **Wrong conclusion:** each row's own checks passed, so the report is complete.
- **Rule:** before posting, read every video's frames for the run's patients, not only the row's own. A Case Management patient drops out five minutes after their page was last open (app-map); explain any such change in the report.

## A boundary row whose boundary value is not on screen

- **Symptom:** test 5's video showed the entry closing, but no frame showed the suspicion's date, which was the boundary under test (PR #2724 review).
- **Wrong conclusion:** the logged server date makes the video the evidence.
- **Rule:** record the step that sets the boundary value (the visit, its "Began" date) in the same video as the step that tests it, or put the value on screen.

## A recorded pane read with no check or mark

- **Symptom:** the re-run videos' moment lists held only "all uploaded"; the seconds of each pane reading had to be found by reading frames (PR #2724 re-test).
- **Wrong conclusion:** an on-screen stamp is enough for the moments list.
- **Rule:** end every recorded reading with `qa.check` or `qa.mark` naming what the screen shows, so `qa-evidence.sh moments` lists it.

## A foreground wait over two minutes (met again)

- **Symptom:** a `sleep 150` and a 34 × 5 s loop each passed the Bash call's default 120 s and moved to the background (PR #2724 re-test).
- **Wrong conclusion:** none; but each cost a background task.
- **Rule:** the same pit as "A foreground wait on a background chain". Set the call's `timeout` and keep each wait under it (`sleep 110` with `timeout: 118000`).

## Expecting a list of methods in the order they were ticked

- **Symptom:** test 1's first take failed: "IUD, Condoms" expected, the pane read "Condoms, IUD" (PR #2729).
- **Wrong conclusion:** the pane shows the wrong methods.
- **Rule:** a multi-choice record is a set; the pane joins it in the set's own order, not the tap order. Compare the methods sorted, or read the order from develop first.

## `require` in a driver command body

- **Symptom:** a hold reader failed at its last line with "require is not defined"; its return value was lost, though its logs and video were kept (PR #2729, develop control).
- **Wrong conclusion:** the reading failed and must be run again.
- **Rule:** the body runs as an ES module function: use `(await import('node:fs'))`, as with `node:child_process`. Log each reading as it is made, so a failure at the end loses nothing.

## A video that runs ahead of its moments on a still screen

- **Symptom:** frames at the logged second showed the next screen, 2–3 s later: the main menu instead of the Laboratory tabs, a Case Management list scrolled back to the top (PR #2732).
- **Wrong conclusion:** the check passed on a screen the video never shows, or holding 3 s after a check is enough.
- **Rule:** keep something moving while recording: a 100 ms ticker in a corner kept the video within 0.1 s of the moments. Add it again after every reload. Read the frame at every listed moment, and leave out moments whose frame does not match.

## The page clock left moved on after a row

- **Symptom:** three group rows ran with the app clock 6.5 min ahead, left from the five-minute row before them (PR #2732).
- **Wrong conclusion:** none here, as the day stayed the same; near midnight it would change "today".
- **Rule:** `localStorage.qaDateOffset` outlives the row. Set it back to 0 at the end of every row that moves it.

## Showing a patient absent from a Case Management pane

- **Symptom:** the develop control's "not listed" frames showed only the top of the list; the mouse wheel did not move it (PR #2732).
- **Wrong conclusion:** a frame of the pane proves the absence.
- **Rule:** scroll the last `.follow-up-entry` into view with `scrollIntoViewIfNeeded()`, hold, then check. Say in the label that the list is at its last entry.

## Expecting the CHW acute-illness chain to end on the encounter page

- **Symptom:** the check "diagnosis is Uncomplicated Malaria" failed at the end of a preparation (PR #2732).
- **Wrong conclusion:** the diagnosis was wrong.
- **Rule:** the CHW chain ends on the progress report, which names it "Malaria Without Complications". Read the diagnosis from the server or the progress report.

## Writing an expected count from a guess (met again)

- **Symptom:** a hold row's first PR take checked "today's Laboratory lists the same tests as before" and failed; today's Laboratory shows only History until the earlier result is entered. The second take checked "no past diagnosis" against `(empty)`, and the server stores `none` (PR #2732, row 13).
- **Wrong conclusion:** none; the run stopped on its own checks, but each take spent a fixture.
- **Rule:** in a hold row, log the values and compare them with `develop`; check only the steps that reach a screen. A value the app stores is read first, never written from a guess.

## A stamp left on the page by a failed command

- **Symptom:** a failed command's on-screen stamp stayed on the page. The next helper's Save click was refused ("`#qa-stamp` intercepts pointer events"), and a retry toggled its danger sign off. A later video opened with the old stamp (PR #2732).
- **Wrong conclusion:** the helper or the form is broken.
- **Rule:** a fixed `div` outlives the command that drew it. Remove `#qa-stamp` at the top of every body, and read the form before retrying a helper that clicked part of it.

## A recorded body run without its `ARG`

- **Symptom:** a recorded row's stamps read "undefined build" (PR #2732, row 12's first take).
- **Wrong conclusion:** none; the video had to be recorded again under a new name.
- **Rule:** a body that stamps `ARG.build` needs `ARG` set on the command line. Look at one frame of each new video before posting it.

## Listing a new branch as "not covered" because the run did not reach it

- **Symptom:** the report review sent PR #2732 back. The diff's new "sessions still loading" outcome had no row, only a "not covered" line, and five non-test files had two hold rows.
- **Wrong conclusion:** a branch the fixtures never hit can be declared a gap.
- **Rule:** each outcome a diff adds gets a boundary row; hold its answer back to reach a loading state. Count hold rows against the non-test files before running the plan.

## Picking a calendar day by its number when the month opens with disabled days

- **Symptom:** an end date of 30/11/2026 never took: three tries read 21/11/2026 (PR #2739).
- **Wrong conclusion:** the calendar or the PR drops the pick.
- **Rule:** the end-date calendar greys the days before the start date as `td.date-selector--disabled`, and those include the previous month's last week. Exclude `.date-selector--disabled` as well as `.date-selector--dimmed`, then read the input back.

## Expecting admin report figures for days the report data does not reach (met again)

- **Symptom:** the PR's report for 01/12–21/12/2026 showed only zeros, and the row's "shows figures" check failed (PR #2739).
- **Wrong conclusion:** the PR breaks the report after the end date is picked again.
- **Rule:** the same pit as "Writing an expected count from a guess". Completion and Statistical Queries read precomputed data, so recent days can be empty. Set the range directly first and see which months have figures.

## Counting the numbers in a report's text to tell an empty report

- **Symptom:** a develop control "report shows only zeros" failed on a Demographics report that was all zeros (PR #2739).
- **Wrong conclusion:** develop still shows figures for an empty range.
- **Rule:** row labels hold digits ("0 - 1M", "2Y - 5Y"). Count only lines that are a bare number or percentage.

## Matching a scorecard row's whole text for "v"

- **Symptom:** a check that every Child Scorecard row has no "v" failed, while each cell read x (PR #2742, test 11).
- **Wrong conclusion:** the PR still ticks the rows.
- **Rule:** row labels hold the letter ("Provide", "VUP"). Read the cells only: `span.green` / `span.red` inside `.months`.

## Reading a develop commit in the version label as the PR head

- **Symptom:** with the PR overlaid, the label read `29e0255c0`, a short hash that looked like the PR's (PR #2742).
- **Wrong conclusion:** the browser runs the PR's build, or a wrong one.
- **Rule:** the label names `develop`'s commit at the last pull. Check the build by a name the PR adds in the loaded `Main.js`.

## A group form's Save pressed after its last step

- **Symptom:** one reopened group NCDA save left four identical revisions on the server (PR #2742, test 5).
- **Wrong conclusion:** the app saves the form several times.
- **Rule:** reopened from the child's Completed tab, the group form stays on screen after its last step saves, so a script looping on Save saves again. Stop at the last step.

## Writing an EGA label from a guess

- **Symptom:** test 3's first recording stopped on its own check: expected "37 Weeks, 1 Day", the report read "37 Weeks, 1 day" (PR #2740, re-recorded on a new woman).
- **Wrong conclusion:** none; but the recorded visit was spent.
- **Rule:** the EGA label writes one day as "1 day" and other counts as "N Days" ("53 Weeks, 0 Days"). Take an expected label from an unrecorded reading, not from memory.

## Two fixtures' setup steps chained before the first one's recording

- **Symptom:** a loop ran the unrecorded "open the participant page" step for child E, then for child B, and only then recorded E's earlier visit. The doses meant for E went to B, under a stamp naming E (PR #2741).
- **Wrong conclusion:** the stamp and the arguments name the child the recording shows.
- **Rule:** run each fixture's pre-step and its recorded body back to back, never two pre-steps in a row. Read the device record by name after each preparation, and delete a video whose stamp names the wrong child.

## A reader the issue names, left under "not covered" (met again)

- **Symptom:** the report listed the admin aggregated NCDA scoreboard as not covered, though the issue's Impact names it; the review sent the PR back (PR #2742).
- **Wrong conclusion:** a declared gap is an allowed gap.
- **Rule:** the same pit as "Listing a new branch as not covered". Every reader the issue names gets a row; "not covered" is only for paths nobody named.

## A ticker lost on `page.goto` inside a recording

- **Symptom:** test 12's develop-control stamp was listed at 0:34; the frame there showed the empty menu, the stamp being on screen near 0:30 only (PR #2742).
- **Wrong conclusion:** the stamp never showed, or the moment's second is right.
- **Rule:** the same pit as "A video that runs ahead of its moments". `page.goto` drops the ticker too: add it again after every navigation, and read each listed moment's frame.

## A "no more doses" check while the next dose is not yet due

- **Symptom:** rows 7 and 8 showed 0/0 with Save on after dose 3, read as "three doses expected"; dose 3 was 20 days old, so dose 4 was not due yet (PR #2741, review finding).
- **Wrong conclusion:** an empty immunisation tab proves no further dose is expected. It also reads 0/0 while the next dose waits for its interval.
- **Rule:** date the last dose more than one interval (OPV: 4 weeks) before the test day, and pair the row with a twin whose extra dose the form does ask.

## Evidence below the fold of a recorded form (met a fifth time)

- **Symptom:** the moment "after a reload the saved birth dose is listed" landed at 0:29 on a frame showing only the header and 3/3; the history came into view at 0:31 (PR #2741 re-test).
- **Wrong conclusion:** a passing check's second shows what it read.
- **Rule:** the same pit. Scroll to the read part before the check, so its logged second shows it; otherwise word the moment by what that frame shows.

## Choosing a hold page from a backlog note

- **Symptom:** the person page was planned as a page where develop already lists the health centers, as the backlog item said; develop listed none (PR #2750).
- **Wrong conclusion:** the backlog item's "not affected" list is a develop reading.
- **Rule:** the same pit as "Calling a row fix before develop has shown the defect", the other way round. Run the develop side before naming a hold row; Clinical was the page that held.

## A restore value read from a field table without its revision

- **Symptom:** a nurse's health centers read 4, 5, 4 in SQL and were restored as three values; the third was a stray row of an old revision (PR #2750, corrected).
- **Wrong conclusion:** the query shows the field's value.
- **Rule:** select `revision_id` and `delta` too, or read the value with `node_load`, before a fixture edit that must be undone.

## A `qa.mark` straight after the wait it names

- **Symptom:** "signed out, login form" was logged at 0:06, where the frame still showed the main menu (PR #2750).
- **Wrong conclusion:** the marked second shows the marked screen.
- **Rule:** hold about a second before `qa.mark`, as before a check, and read every listed moment's frame before posting, not after.

## Pressing back after the last lab tab is saved

- **Symptom:** `.icon-back` after a saved lab correction landed on the participant page (PR #2751).
- **Wrong conclusion:** a save always stays on Laboratory.
- **Rule:** with every lab tab complete, Save returns to the visit by itself. Press back only while `div.page-activity.prenatal` shows.

## Evidence below the fold of a recorded form (met a sixth time)

- **Symptom:** reopened lab forms were checked at the top of the page, so the result was off screen; two tests were recorded again (PR #2751).
- **Wrong conclusion:** a passing check means the video shows it.
- **Rule:** scroll the form before every check on a reopened form, as part of the shared reader function.

## Expecting Health Education after the woman's own HIV test is withdrawn

- **Symptom:** a check expected both HIV questions and failed on develop (PR #2751).
- **Wrong conclusion:** the questions depend only on the partner.
- **Rule:** they need the woman's own Negative result. Keep it on the fixture when the partner is the subject.

## Starting a chain after a failed pairing

- **Symptom:** `qa.freshDevice()` failed with "page.reload: net::ERR_ABORTED" after a build switch; the chain was started anyway and stopped on Device Status, waiting for the main menu (PR #2752).
- **Wrong conclusion:** the build check that followed passed, so the tablet was ready.
- **Rule:** the same pit as "Pairing a fresh tablet right after gulp has rebuilt". Run `stop`, `start --fresh` and `freshDevice` again, and read the session ("Maya at Nyange Health Center") before any chain.

## Expecting the visit page after the last Next Steps save (no Wait)

- **Symptom:** a reader waited 10 s for the visit page after saving Next ANC Visit on a visit with nothing awaited (PR #2752, develop).
- **Wrong conclusion:** the save hung.
- **Rule:** with no Wait step, the last Next Steps save opens the progress report. Press its back arrow to return to the visit, then reopen Next Steps from Completed.

## Setting a report's date range to the last day of a month

- **Symptom:** the Completion report's end date read 24/06/2025 or 23/06/2025 after `setCompletionDateRange` was given 30/06/2025, on every try (PR #2757).
- **Wrong conclusion:** the report refuses that date, or the range is close enough.
- **Rule:** read both dates back after setting them. Pick a day in the middle of a month (10/07/2025 worked on the second try) and repeat until they match.

## Scrolling a form for a check that reads the page

- **Symptom:** a check passed on a ticked HIV medicine that was below the edge of the video, so the recording had to be made again (PR #2757).
- **Wrong conclusion:** a passed check means that its frame shows the value.
- **Rule:** scroll the value into view before the check. The HIV medicine list is longer than the screen; look at the frame before restoring `develop`.

## Shell functions that share the names of their arguments

- **Symptom:** the first PR chain stopped after registration with "missing |": a wrapper kept `v` and `n`, and the function it called overwrote both, so the video name and the body files were shifted (PR #2758).
- **Wrong conclusion:** a body file is missing.
- **Rule:** bash variables are global. Declare `local` in every function of a chain script, before the first recorded row.

## A server value checked with its "empty" mark written from a guess

- **Symptom:** a develop control stopped on its last check, "the HIV record is open": the reader printed nothing, not `-`, for a date field holding an empty value (PR #2758).
- **Wrong conclusion:** the record was closed, or the save failed.
- **Rule:** the same pit as "Writing an expected count from a guess". Run a new server reader once on an open and on a closed record before a chain checks its output.

## A mother's child reads "Not Found" on a freshly paired tablet

- **Symptom:** the first PR-side run on a mother with a child stopped: Family Members showed "The server indicated the following error: Not Found". Develop had passed on a tablet that registered the family itself (PR #2759).
- **Wrong conclusion:** the PR broke the mother's page, or the child did not download.
- **Rule:** the person page needs the group list, whose request fails with 404 during pairing and is not repeated (B-731). Reload the app after `qa.freshDevice()`, before any row that opens a relative.

## A page counter that counts the load before pairing

- **Symptom:** "the app was not reloaded" failed with 2 loads; the second load came before the pairing code was entered, while the service worker was installing (PR #2767).
- **Wrong conclusion:** something reloaded the app after pairing.
- **Rule:** count reloads from the tap that sends the pairing code, kept in `sessionStorage`. Wait about 6 s after `start --fresh` before `freshDevice()`; two pairings started at once failed with "net::ERR_ABORTED" or "Execution context was destroyed".

## Looking for groups among the general data

- **Symptom:** a wait for a changed group in `dbSync.nodes` never ended, and the command was cut off with no reply (PR #2767).
- **Wrong conclusion:** the group did not download.
- **Rule:** groups (`clinic`) are health centre data, in `shards`. The same pit as "Reading the wrong IndexedDB store": print the row once before waiting on it.

## Two enrolments for one child linked by a nurse

- **Symptom:** a child linked into Nyange I had a second enrolment, in the village's CHW group, created in the same second (PR #2767).
- **Wrong conclusion:** the tablet saved the group twice.
- **Rule:** the server adds it (`hedley_chw_process_new_participation`), for any group but CHW and ACHI. List each enrolment's group, not only the count.

## Two chains of driver commands at once

- **Symptom:** a chain moved to the background was still running when the next one started. One video held another scenario, and three commands answered "driver not running" (PR #2768).
- **Wrong conclusion:** the driver had crashed.
- **Rule:** wait for a chain's last output before starting another. The driver misses its 2 s alive check while it encodes a video, so retry `qa.sh state` before restarting it.

## A later visit expected to skip the HBA1C question

- **Symptom:** a later visit still asked "Has patient previously performed HBA1C test and got results?", and the row stopped (PR #2768).
- **Wrong conclusion:** the PR changed the form.
- **Rule:** the question is skipped only when an earlier test was under 6 months old at its own visit. Older ones are stored as `to-be-done-at-hospital` (B-474), and are also absent from Lab Results.

## A first download in several parts, left under "not covered"

- **Symptom:** the review sent the report back: the reset the PR adds to runs after every part of the general download, and no row split it (PR #2767).
- **Wrong conclusion:** naming the case under "not covered" is enough.
- **Rule:** the same pit as "Listing a new branch as 'not covered' because the run did not reach it". When the changed code runs once per downloaded part, add a row that splits the download in the browser (app-map, Device, sync and local data), and check which download carries the records.

## A recorded pairing run in one foreground call (met again)

- **Symptom:** a recorded pairing plus two walks through the groups took over 115 s; `timeout` killed the call and the video was lost (PR #2767 re-test).
- **Wrong conclusion:** the app hung on the PR's build.
- **Rule:** the same pit as "A foreground wait over two minutes". A recorded pairing of Nyange alone takes 40 to 70 s: start the runner with `run_in_background` and wait in capped loops.

## A changed function's callers counted by screen, not by call

- **Symptom:** the review sent the report back: `bloodGlucoseSaveMsgs` has five callers and four had a row. The fifth was in the same file as the fourth (PR #2768).
- **Wrong conclusion:** the antenatal Lab Results row covers `RecurrentActivity/Update.elm`.
- **Rule:** grep the callers and give each line its own row or a "not covered" line. In that file, `updateLabsHistory` serves a page of its own, reached with Update at a later visit.

## An earlier antenatal visit with no end date

- **Symptom:** a visit made on a page clock 14 days back left Subsequent Antenatal grey and First Antenatal open (PR #2768 re-test).
- **Wrong conclusion:** the visit must first be completed on the tablet.
- **Rule:** the visit is still open. Upload it, `backdatePrenatalEncounter(name, 14)` to end it, sync, reload (app-map, two-visit fixture).

## Backdating a visit that is not uploaded yet

- **Symptom:** `backdatePrenatalEncounter` ran without an error, but the visit kept today's date and no end, and the next command timed out waiting for Postpartum (PR #2775).
- **Wrong conclusion:** the participant page or its button is slow.
- **Rule:** sync until nothing is left to upload, then backdate, then read the visit's dates on the server before starting the recorded test.

## A Next Steps frame that cuts off the question

- **Symptom:** the check read "hospital referral asked, unanswered" from the page, but the video frame ended above the question (PR #2775, tests 1 and 2).
- **Wrong conclusion:** the passing check makes the frame evidence.
- **Rule:** on Next Steps › Referral, scroll to the question before `qa.check`. Look at the first video's frames before recording the rest.

## A wrapper that hides a failed driver command

- **Symptom:** a chain of scripts went on after a failed one, because its output was piped through `grep` (PR #2775).
- **Wrong conclusion:** the chain finished, so each step passed.
- **Rule:** use `set -o pipefail` in any wrapper around `qa.sh run`, and join dependent steps with `&&`.

## A check at the last moment of a screen

- **Symptom:** the frame at a logged second showed the main menu, not the form that was checked (PR #2777, after re-pairing).
- **Wrong conclusion:** the check passed, so its second shows the screen.
- **Rule:** when the next step leaves the screen, wait 2–3 seconds after `qa.check`. Record again rather than change a second.

## No console errors, searched for in the wrong way

- **Symptom:** a search for `consoleErrors` in the saved replies found nothing on both builds (PR #2777).
- **Wrong conclusion:** nothing found may mean that errors were never recorded.
- **Rule:** the driver leaves the key out when there were no errors. A pairing reply lists its 404s, which proves that the key works.

## A dialog hides the row the video should show

- **Symptom:** the check read the NCD report's rows behind the WhatsApp confirmation, but the dialog covered them in the video (PR #2789).
- **Wrong conclusion:** the check passed, so the video shows the rows.
- **Rule:** look at the frame. When a dialog covers the rows, move it with a CSS transform, add an on-screen note saying so, and record again.

## Lab Results card missing after a result is entered

- **Symptom:** reopening the recurrent antenatal encounter from ANC Labs showed no Lab Results card (PR #2789).
- **Wrong conclusion:** the entered result can no longer be changed.
- **Rule:** the page may open on Completed, which can be empty. Click `#pending-tab` first; the card is there while another test still waits.

## A fault that comes and goes, tested with one send

- **Symptom:** every first send of a report had the right font; one of four repeats did not (PR #2797).
- **Wrong conclusion:** the font is fixed.
- **Rule:** when the issue says "sometimes", repeat the action at least ten times on each build and report the rate on both.

## A service worker that does not serve a copied page

- **Symptom:** a waiting photo, and all fonts offline, failed in the WhatsApp screenshot step but load in the app (PR #2797).
- **Wrong conclusion:** the test's own network rules block them.
- **Rule:** html2canvas works in an iframe the service worker does not control. Compare an image load in the page and in a fresh iframe.

## Local photo addresses hide what a live site does

- **Symptom:** locally an uploaded photo has the server's address, not the app's, so it fails in the sent image anyway.
- **Wrong conclusion:** the local result holds for a live site, where both share one address.
- **Rule:** rewrite the person's `photo` in `shards` to the app's address, forward it to the server, and say so in the report.

## An upload checked by its file name

- **Symptom:** the image on the server had another name than the one made on the tablet.
- **Wrong conclusion:** the wrong image was uploaded.
- **Rule:** the upload step makes a new random name. Compare the files' SHA-1.

## A helper that opened a second visit

- **Symptom:** a woman with a finished-looking antenatal visit reopened with ten activities to do.
- **Wrong conclusion:** the visit's data was lost.
- **Rule:** list her encounters in IndexedDB first. The script had pressed First Antenatal Encounter again and made a second one.

## A "sometimes" fault tested by repeating it

- **Symptom:** the sent report had the wrong font in some sends only (PR #2797).
- **Wrong conclusion:** a few good sends in a row prove the fix.
- **Rule:** find what arrives late and hold it back, so `develop` fails every time. Then run the PR the same way, and repeat sends as well.

## The nurse's name for a well child visit

- **Symptom:** `registerChild` with "Well Child Visit" timed out for the nurse.
- **Wrong conclusion:** the encounter type is switched off.
- **Rule:** her button is "Standard Pediatric Visit"; pass that text with the `well-child` type.

## A hold row reported from the PR side alone

- **Symptom:** the review sent back a server record row that named no `develop` value (PR #2797).
- **Wrong conclusion:** equal fingerprints on the PR prove that nothing changed.
- **Rule:** run every hold row on `develop` as well. Save its record to a file, and show both in one table.

## A file format branch left out of the plan

- **Symptom:** a new check for JPEG files let other files through, and no row used one (PR #2797).
- **Wrong conclusion:** all photos are JPEGs, since the fixtures are.
- **Rule:** read `acceptedFiles` of the photo field, and give each format the diff treats differently a row.

## A tablet left over from a run with a broken photo

- **Symptom:** the first sync answered HTTP 500, `Invalid data value given` for `field_photo` (PR #2797).
- **Wrong conclusion:** the change broke the upload.
- **Rule:** a removed photo file jams that tablet's upload queue. Start the next run with `--fresh`.

## Expecting a nurse's later visit to open the report

- **Symptom:** a row for the report with no back arrow waited 15 s after the nurse pressed Subsequent Antenatal; the visit page had opened (PR #2806, develop).
- **Wrong conclusion:** the report no longer opens for a new visit.
- **Rule:** only a community health worker's new antenatal visit, for a woman a nurse has seen, opens the report first (`generatePostCreateDestination`). Read who reaches a branch before building its fixture.

## Editing a runner script while a chain uses it

- **Symptom:** a chain stopped after its first step, and that step's reply was lost, though the child had been registered (PR #2807).
- **Wrong conclusion:** the registration failed, so register the child again.
- **Rule:** never edit a runner or library script while a chain runs; bash reads it as it goes. Check IndexedDB before repeating a step.

## An empty Immunization History that differs between builds

- **Symptom:** the pane had no vaccines on the PR and all of them on `develop`, for one child (PR #2807).
- **Wrong conclusion:** the change broke the pane.
- **Rule:** the vaccines are listed only once the child has a pediatric or Child Scoreboard visit. Opening a scoreboard visit between two readings changes the fixture; read both builds from the same state.

## Attaching more than 50 videos to one comment

- **Symptom:** `gh pr comment --attach` refused 53 videos: "accepts at most 50 values per command" (PR #2809). Nothing was posted.
- **Wrong conclusion:** none.
- **Rule:** split the recordings into comments headed "part 1 of 2" and "part 2 of 2", cut between two tests, and count `<video` in each.

## A control on a child whose "today" row already ran

- **Symptom:** none here; caught before the control chain ran (PR #2809). Tests 1 to 3 and today's visit used one child, so the control would have read a child with a complete visit today.
- **Wrong conclusion:** a fixture that only the report reads can serve every build.
- **Rule:** a row that enters data today ends its child for every later build. Build a second child for the controls, and run the builds so that its "today" row comes last.

## Taking `develop` as the only control of a stacked PR

- **Symptom:** the issue's second case (malnutrition "Ongoing" again after a late Follow Up) does not happen on `develop`, only on the parent PR's build (PR #2809).
- **Wrong conclusion:** the issue is wrong, or the row passes on both builds.
- **Rule:** an issue raised on a stacked PR describes the parent's build. Run the controls there, read `develop` as well, and name in the report the build of each control.

## A `hasText` string that matches a button in another case

- **Symptom:** a check for the "Prior Diagnosis" heading matched the "REVIEW PRIOR DIAGNOSIS" button, pressed back, and left the page; the recording was made again (PR #2809).
- **Wrong conclusion:** the report closed by itself.
- **Rule:** a string in `hasText` ignores case. Look for the heading's own element, or use an anchored regex.

## Calling a helper without its type argument

- **Symptom:** `h.prenatal.startPrenatalEncounter(page)` failed with a strict mode violation: First Antenatal and Postpartum both matched (PR #2814).
- **Wrong conclusion:** the helper cannot start a visit for a woman with no visits.
- **Rule:** without `'first'`, `'subsequent'` or `'postpartum'` the helper looks for any enabled button. The driver runs plain JS, so nothing reports a missing argument: read the signature first.

## A dashboard figure compared by its hash

- **Symptom:** the hash of `hedley_stats_get_spv_data()` changed after records were deleted, with the same length (PR #2818).
- **Wrong conclusion:** the deleted records were counted in the dashboard.
- **Rule:** the function returns its children in no fixed order, so the hash changes between two runs. Sort the data before comparing, and run it twice first.

## The tester's own label hides the value

- **Symptom:** in the group session video, the build label at the bottom left covered "Previous measurement"; the check read the page and passed (PR #2818).
- **Wrong conclusion:** the recording shows the value.
- **Rule:** scroll the value to the middle of the screen. Look at the frames before deleting the records and restoring `develop`; here the PR had to be put back.

## A label with the date of the previous command

- **Symptom:** a visit a week later was recorded with the label "tablet date 31/12/2026" (PR #2818).
- **Wrong conclusion:** the page clock was not moved.
- **Rule:** each driver command starts with fresh variables. Read the offset for the label from `localStorage.qaDateOffset`, not from a variable set by an earlier command.

## An earlier take leaves values in the list

- **Symptom:** tests 4 and 18 opened with values no posted video enters. They came from first takes whose recordings were replaced (PR #2818).
- **Wrong conclusion:** the reader knows the tester typed them; the review could not tell them from a defect.
- **Rule:** repeat a take on a new child. When a list opens a test, its rows must match the end of the video before.

## "The figures are the same" without the figures

- **Symptom:** a report row compared on the server had no figures and no video, and the review sent it back (PR #2818).
- **Wrong conclusion:** a server comparison needs no recording.
- **Rule:** give both sets of figures and record the screens that show them. Add a value that would change them if counted, such as a 3 kg weight.

## An issue sentence with no row

- **Symptom:** #2812 says earlier visits "do not close a follow-up"; no row, test or "Not covered" line named it (PR #2818).
- **Wrong conclusion:** the diff does not touch follow-ups, so there is nothing to check.
- **Rule:** before running, match every "does not" sentence of the issue to a row, a named test or "Not covered".

## A date helper that sets no date while recording

- **Symptom:** `setDateRange` and `setCompletionDateRange` left an earlier start date while recording, so the figures were too high. Unrecorded, the same calls gave the right range (PR #2818).
- **Wrong conclusion:** the figures changed between two readings.
- **Rule:** read `div.form-input.date` after setting a report's dates, and check it before reading any figure.

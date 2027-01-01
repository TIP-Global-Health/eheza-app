# QA App Map — E-Heza

What a tester who knows the app carries in their head and the e2e helpers do not: accounts,
which screen shows what, sync gates, and the parts of routes no helper drives. Correct this
file whenever reality disagrees with it, merging each fact into the section it belongs to.

How to fill a form and press on is in `client/e2e/helpers/`; selectors and per-encounter
mechanics are in `../../e2e-test/references/e2e-knowledge-base.md`. Neither is repeated here.

## Environment

- App URL `http://localhost:3000`, served by `ddev gulp` from the **main tree** — whatever
  branch that tree is on.
- `span.version` (top right) reads `Version: <short hash>`. Clicking it (`div.version-env`)
  opens the service-worker page, where a new build is applied: after gulp rebuilds, CHECK FOR
  UPDATES, then ACTIVATE NEW VERSION OF THE APP, then reload. When the update is already found, the page
  shows only ACTIVATE. Each browser profile keeps
  its own service-worker cache, so two browsers can show two builds at the same time —
  always read the version in the browser doing the run.
- `EHEZA_SITE` (rwanda / burundi) is set in `.ddev/config.local.yaml`.
- The tablet takes its site from each general download: `ddev drush vset hedley_general_site_name burundi`, then
  `syncAndWait`, and localStorage `syncInfoGeneral.site` reads `burundi`. No ddev restart is needed. Set it back to
  `rwanda` before the run ends.
- Drupal admin: `admin` / `admin`.
- GitHub CLI 2.99 or later is required: it is the first with `--attach` for videos, and
  older ones fail on this repo's `gh issue view` / `gh pr view` (Projects classic).
  With 2.103, `gh issue view <n> --comments` and `gh pr view <n> --comments` printed nothing, no error:
  read them with `gh api repos/TIP-Global-Health/eheza-app/issues/<n>` (and `/comments`, `pulls/<n>/comments`).
- Hedley scripts run as `ddev drush scr profiles/hedley/modules/custom/<module>/scripts/<file>.php`.
  Most take `--dry_run` and `--nid` (only records after that nid), so a run can be limited
  to the records it created. In your own `drush scr` script, `drush_get_arguments()` holds two
  entries before the script's own arguments (read from index 2).
  The script must sit inside the project, which the container sees as `/var/www/html/…`: a scratchpad
  path fails with only `exit status 1`. Copy it into `client/qa-recordings/.driver/` (gitignored) first.
  Give the container's full path (`/var/www/html/client/qa-recordings/.driver/<file>.php`); a path relative to the project is not found.
- A measurement node is found by its patient: join `field_data_field_person` to the person
  node and match its title (`E2ETest <firstName>`).
- A prenatal encounter's diagnoses on the server: `field_data_field_prenatal_diagnoses` by encounter nid; the encounter reaches the person
  through `field_individual_participant` → the participant's `field_person`. A referral saved in Next Steps is a `prenatal_send_to_hc` node;
  a hospital referral is in its `field_referrals` (`hospital`, `hospital-referral-form`; ultrasound `us`, `us-referral-form`), not `field_send_to_hc`.
  A CHW's referral is `field_send_to_hc` (`refer-to-hc`, `referral-form`, `accompany-to-hc`), or `none` with `field_reason_not_sent_to_hc` (`client-refused`).
  A nurse's declined hospital referral stores `field_referrals` `none` with `field_reasons_for_non_referrals` `hospital-client-refused`; an ultrasound one `us`, `us-referral-form`.
  Since #2594 the record also holds `field_phase_recorded` (`initial` / `recurrent`): the visit part that last gave or changed the hospital answer; empty on older records and when no hospital answer was given.
- A pregnancy (`individual_participant`) holds its outcome in `field_outcome` (`live-at-term`, `still-at-term`, …), `field_date_concluded` and the newborn in `field_newborn`.
- Yes/No follow-up fields on the server: `field_send_to_hc` + `field_reason_not_sent_to_hc`, `field_health_education_signs` + `field_reason_not_given_education`,
  `field_treatment_ongoing` + `field_reason_for_not_taking` / `field_missed_doses` / `field_adverse_events`, `field_treatment_history`, `field_administration_note`.
  The "no answer" value is stored as `none` (0 for doses).
- A **server reinstall** (`server/install`) wipes every device, person and pairing, restores
  the migration devices (Tablet 1 `12345678`, Tablet 2 `87654321`) and turns the feature
  flags back on. A browser profile from before it holds credentials for a database that no
  longer exists: start the driver with `--fresh`.
- Every upload failing, with the watchdog showing `Autoloader not found: …/sites/all/vendor/autoload.php`
  and `Class 'Ramsey\Uuid\Uuid' not found`, means the server's Composer libraries are missing. The
  user runs `ddev exec 'cd .. && ./scripts/composer-install.sh'`. It installs the versions of the
  committed `server/composer_manager/composer.lock`.
- A PR that adds a Features field instance: overlay its `server/` files and run `ddev drush cc all`; that alone created the instance
  (`field_config_instance`), and `drush fr <module>.field_instance` then reported "already matches defaults". Restoring the files leaves the unused instance behind.
- A PR that adds a content type: the same overlay and `cc all` create the type, its fields and permissions (#2818). After the restore,
  the type, fields, permissions and variables stay in the database. Delete the records first, or tablets on develop stop at "Downloading".
- A server-only PR's files can be overlaid one module at a time (`drush cc all` after each): the half still on develop is the control for its own row
  (PR #2644: upload handler first, the CSV export module later). A file the PR adds is untracked after `git reset`; delete it when restoring.
- Person name columns (`node.title`, first, second, spouse, next-of-kin names) are `utf8` locally, as on live: a 4-byte character in an uncleaned field
  fails the upload with HTTP 500 (watchdog `1366 Incorrect string value`). Device Status then reads "Status: Error" with "Remaining for Upload: 0".
  PR #2666 removes 4-byte characters from every other uploaded text, so only develop without it refuses a batch number, a note or a phone number.
- An upload naming a uuid the server lacks answers 400 "Could not find UUID: …", logs `[MAIN] … [DATA] …` under watchdog type `hedley_restful` and saves a
  `sync_incident` node (admin `/node/<nid>` shows Incident details); the tablet then posts `/api/report-incident-details`. One incident per device and uuid.
- Re-pairing an already-paired device needs super user mode
  (`ddev drush vset hedley_super_user_mode 1`, back to 0 after).
- `node_delete` on the server fails with "Content deletion is forbidden!" unless super user mode is on; hide a stray record with `field_deleted` 1 instead.
  A person with measurements refuses it ("Person got measurements. Can not be marked as Deleted."); a person with none takes it, and the device row then reads `deleted: true`.
- An app reload while an upload is in flight sends the batch again, and the server stores both: every record twice under one uuid. The next edit of one
  answers HTTP 500 ("UUID … is already used on node"), and that device's uploads stop (seen once, PR #2619 run, 33 changes).

## Feature flags

`ddev drush vset hedley_admin_feature_<name>_enabled 1|0`. The canonical list is
`hedley_admin_get_available_features()` in `hedley_admin.module`. A screen behind a disabled
flag simply does not appear.

- Stock Management needs `stock_management_hc` (nurse) or `stock_management_village` (CHW).
  A local database can still carry `hedley_admin_feature_stock_management_enabled`, which nothing reads.

## Accounts and roles

| account | PIN | after sign-in |
|---|---|---|
| Nurse Maya | 1234 | picks a health centre: Muhondo or **Nyange** (QA uses Nyange) |
| CHW Jojo | 2345 | picks a village: Akanduga at Mbirima, or Busake at Busake |
| Lab technician | 3333 | picks a health centre; the menu has only Case Management and Device Status |

- Server side, nurse nodes are Maya 190, Jojo 191, PhePhe 192 (nurse), YumYum 193 (CHW), LabTech 194.
  Every one holds both centres (`field_health_centers` 4 Nyange, 5 Muhondo); the CHWs hold
  `field_villages` 140 Akanduga and 165 Busake; 163 Buhara and 188 Gahama are unassigned.
  An `entity_metadata_wrapper` save makes a new vid, which the device downloads.
- Villages by health centre: Akanduga 140 and Buhara 163 are at Nyange (4); Busake 165 and Gahama 188 at Muhondo (5).
  For two villages of one centre, add 163 to Jojo's `field_villages` (wrapper save, sync), then set back to 140, 165.
- On the device a nurse is a `nodes` row with `type: 'nurse'`, `label`, `vid`,
  `health_centers` and `villages` (uuids). The location picker lists `p.select-location ~ button.ui.primary.button`.
- **Login form in place of another page** ("You must sign in before you can access the … Page"): open a page, back to the main page, Sign Out, then `page.goBack()` until
  the text shows. A reload keeps it. Since #2750 its list has buttons on every page; develop lists none after a reload or five minutes, except on Clinical.
- Unassigning the selected location puts the list in place of the open page about 5 s after the server edit (`syncSpeed` idle 3000), with no Back button needed.
  Set `field_health_centers` / `field_villages` with `node_load`, `$node->revision = TRUE`, `node_save`. Maya's own list is 4, 5: `field_data_field_health_centers`
  also shows a stray row with revision 190, so read the row's `revision_id` before restoring.
- Switching account keeps the device paired: `qa.signIn(pin, location)` goes to the main
  menu, signs out, enters the PIN and picks the location — about a second.
- Individual encounters offered — nurse: Acute Illness, Antenatal Care, Child Nutrition,
  Noncommunicable Diseases, Standard Pediatric Visit. CHW: Acute Illness, Antenatal Care,
  Child Nutrition, Well Child Visit, Child Scorecard, TB Management, HIV Management.
- Family Encounter (flag `family_nutrition`) is CHW-only: Clinical → `button.family-assessment` → Nutrition Encounter.
  Its search lists adults of the chosen village.
- **The newborn exam (Birth History) is CHW-only.** A nurse always starts a `PediatricCare`
  encounter, which never offers it (`Pages/WellChild/Participant/View.elm` picks
  `NewbornExam` only for a CHW and a child under two months).
- A CHW's participant search, and the CHW's Participant Directory, list only people living in the chosen village. A nurse's registration
  puts a woman in Birambo, so a woman both roles must open is registered by the CHW: Akanduga
  belongs to Nyange, where the nurse finds her.
- Group sessions: a CHW goes Clinical → Group Encounter to "Begin a new encounter" (`#group-encounter-types/`,
  `div.page-encounter-types`). Its `button.encounter-type` "Child Nutrition" opens today's session's Attendance (`div.page-attendance`,
  `#session/<uuid>/…`), creating the session when the village's group (Akanduga CHW group, clinic nid 141) has none today. A nurse goes Clinical → Group
  Encounter → programme → group.
- A "no session today" fixture: set `field_deleted` 1 (with `node_save`) on the group's `session` nodes dated today, then sync and reload.
- Education Session (CHW): every tap on Clinical → Group Encounter → Health Education creates a new session; leaving by the back arrows leaves it open.
  After the topics, Attendance lists the village's adults (`.participants-list .item .content .header`) behind "Display all participants" or the name
  filter (`input[placeholder="Enter participant name here"]`, "No matches found"). Server: `education_session`, `field_participating_patients`.

## Device, sync and local data

- Pairing codes are single-use. `qa.freshDevice()` uses `88888888` and titles the device
  "QA Device …"; the e2e runs use `99999999` and delete every device titled "E2E…".
- The pairing lives in the service worker's `config` cache, not in localStorage, so only an
  empty profile (`qa.sh start --fresh`) can be paired anew; `qa.freshDevice()` refuses
  any other.
- `page.reload()` on a deep route (a registration form) keeps the CHW signed in with the village chosen and reopens that route;
  only a load of `/` asks for the village again.
- After pairing, general data (nurses, villages, health centres) must download before a PIN
  works: "Your PIN code was not recognized" straight after pairing means not synced yet.
- **A health centre downloads nothing until its "START SYNCING" button on Device Status is
  pressed**; choosing it at sign-in does not start it. Until then Clinical shows "Data is not
  synced". `qa.freshDevice()` does this for Nyange.
- The upload lane then idles (Sync Settings → Idle time, default 600 s; after an error it
  sleeps that long). "TRY SYNCING WITH BACKEND" on Device Status forces a round;
  `h.common.syncAndWait(page)` presses the sync icon, waits for Success, and goes back to the page it came from.
- Sync Settings sits behind Device Status's top-left "Sync Manager" link (`summary` "Sync
  Settings"). Idle time 5000 ms, saved there, goes to localStorage `syncSpeed` and makes general
  downloads land within seconds — the way to sync on the PIN and location screens, which have no sync icon.
- Sync timing: the app's clock (`currentTime`) moves every 10 s, so a download is sent again 30–40 s after it was sent; after a failed reply the loop ticks at the offline pace (10 s). A `UserPage` never reloads itself after a long sync; Device Status can.
- Device Status shows each health centre in a `.health-center` block, with Last Successful
  Contact, Remaining for Upload, Remaining for Download and Status in `.sync-status`.
- "Status: Success" alone does not prove the upload: check "Remaining for Upload: 0" too.
  Queued changes are the IndexedDB `nodeChanges` and `shardChanges` rows.
- Device Status has "Error log" and "Sync Manager" debug panels behind its top-left links.
- **Stopping the service worker** (Chrome does it to an idle worker): `cdp = await page.context().newCDPSession(page)`,
  listen to `ServiceWorker.workerVersionUpdated` (the `activated` version's `runningStatus`), `ServiceWorker.enable`,
  then `ServiceWorker.stopAllWorkers` and wait for `stopped`. The next `/sw/` request starts it again.
- The page has the app's Dexie instance as global `dbSync`: `shardChanges` rows carry an auto-increment `localId`,
  so "rows added by this save" is `where('localId').above(<last before>)`, which a sync that deletes rows cannot fool.
  Service-worker save failures land in `dbErrors` (`Dropped <method> <type> <uuid>: …`).
- IndexedDB `sync` stores: `nodes` (general data only, ~36 rows), `shards` (authority data:
  persons, relationships, measurements, and group `session` rows with `clinic` and `scheduled_date.value`), `nodeChanges` / `shardChanges` (queued uploads),
  `authorityPhotoUploadChanges` (`{localId, photo, fileId}`, `fileId` null until the file
  uploads), `deferredPhotos`, `syncMetadata`, `statistics`.
- The upload is a main-thread XHR to `/api/sync`, so `page.on('request')` in the driver sees
  its body (`request.postData()`). That is the only way to tell a dropped key from a null
  one, since the backend treats both alike. Downloads go through the service worker.
- **Changing an upload on its way**: `page.context().route(/\/api\/sync(\?|$)/, …)`, and for a POST `route.fetch({ postData: <edited JSON> })` then `route.fulfill({ response })`.
  It sends what an older app would (a phone number with an emoji: the form takes digits only) or a reference the server lacks. The reply's status and body are readable there.
- **Holding a sync download in flight** (to land a save during it): `page.context().route(/\/api\/sync/, …)`
  sees the download GETs, though `page.route` does not. Downloads are `GET /api/sync` (general) and
  `GET /api/sync/<hc uuid>` (authority). The same URL with `statistics=1` is the dashboard-stats
  phase, which is not a download: let it through. The request times out at 30 s, so hold under 25 s.
  localStorage `syncSpeed` `{"idle":3000,"cycle":50,"offline":30000}`, then a reload, runs a cycle
  every ~3 s, so a GET is held within a few seconds.
- **Cutting the tablet off from the server**: `page.context().route(/\/api\/sync/, r => flag ? r.abort() : r.continue())` with a flag in a Node global. Uploads and downloads both fail, saves stay in
  `shardChanges`, and a reload still opens the app; the aborted requests show in `consoleErrors`. Unlike `context.setOffline` (pitfalls), this really stops the sync.
- **Holding an upload in flight**: the same `context.route(/\/api\/sync/)` catches the main-thread `POST /api/sync`; hold the one whose
  `postData()` holds `"type":"<bundle>"` (`family_planning`, `nutrition_height`, `aheza_child`). A photo goes up as `POST /api/file-upload`, then
  its record carries `"photo": <fid>`; a record sent before its file has no `photo` key.
- A cycle's last request is the statistics GET (`stats_cache_hash=`); acting just after it lands between two cycles.
- **Holding a device answer** (`/sw/…`, which `route` cannot see): in the page, mark the request in `XMLHttpRequest.prototype.open` by its URL, and wrap every
  `load` listener in `addEventListener` so that a marked request's callback is queued until released. Elm adds the listener before `open`, so decide at the event.
  The page then stays in its loading state. Installed with `addInitScript` and gated on a localStorage counter, the hook survives a reload, so the first answer after it can be held.
- Group photo pages (a child's page, the bulk Photo page): sync is held there. Opened while sync is idle, nothing is sent during the visit;
  leaving does not start a cycle, the next idle tick does (photos first). Opened while a download or photo upload is in flight, develop re-sent that stage's request about 20 times a second;
  since #2621 the request in flight finishes, its reply is saved, and nothing more goes out until the nurse leaves, when the stage requests again.
- Request kinds by URL: `GET /api/sync` general, `GET /api/sync/<hc uuid>` health centre, the same with `statistics=1` statistics, `POST /api/sync` a record upload (`changes[].type` in the body),
  `POST /api/file-upload` a photo (a main-thread `fetch`; `route.fulfill({ status: 500 })` makes it fail as an upload error). `context.on('request')` logs them all.
- Holding a request while a server change is made: hold it in one driver command, run drush from the shell, release in the next command; the held request has not reached the server yet,
  so its reply carries the change. A person's `field_phone_number` shows on the `shards` row; `hedley_stats_calculate_stats_for_health_center(4)` gives the statistics request new data.
- The device's `statistics` store is empty on a fresh pairing after new records reached the server, until the statistics are recalculated there.
- Bulk Photo page: `.participant.card` per child (To Do / Completed tabs), one `#dropzone` form and `#save-form`; a saved photo shows as `.ui.full.segment.photo img`. Two photos taken there queue two
  `authorityPhotoUploadChanges` rows; they upload one request each, then one record upload carries both `photo` records.
- A fixed `div` appended to `document.documentElement` survives Elm's redraws and shows in the video: a way to put a live counter (requests sent) on screen.
- A reload on a session child page or the bulk Photo page comes back on that page, nurse and CHW alike, with no PIN. Its start-up sync is refused there,
  so nothing syncs until the idle tick (10 min by default), even after leaving the page.
- A server edit of a measurement (`entity_metadata_wrapper` save) reached an open encounter page
  about 7 s later with that sync speed.
- **"Not Found" after a fresh pairing** (Family Members, Groups page, Relationship page; for a CHW a dead Child Nutrition tap): the group list is requested on the pairing
  screen, answered 404, and on develop not requested again until a reload. PR #2767 requests it again after the first general download. `qa.freshDevice()` itself does not reload
  the app after pairing; `reloadAndSignIn` and, on an error, `addChild` do.
- **Splitting a first download into parts**: in `page.context().route(/\/api\/sync/)`, `route.fetch()` a download GET, sort `data.batch` by `vid`, keep the first N, leave `revision_count`,
  and `route.fulfill({ response, json })`. The app asks again from the last `vid` it got. Nyange's own first download already comes in 33 parts of 500: Akanduga's group in part 1, Nyange I in the last.
- On a new tablet the group list is read about 10 s before any group arrives; groups are then added to the loaded list as they download (`ClinicRevision`), with no second request (PR #2767, on develop too once the list has loaded).
- Groups (`clinic`) are in `shards`, downloaded with their health centre; villages, health centres and nurses are in `nodes`. A new revision of either: `$node->revision = TRUE`, `node_save`.
- A nurse linking a child into FBF or PMTCT makes the server add an enrolment in the mother's village CHW group too.

## Controls

- Main-menu cards: the click handler is on `div.card > div.image`, not the card or label.
- Clinical: `button.individual-assessment` / `button.group-assessment`.
- Participant search: type in `input.search-input`; each result is `.item.participant-view`.
  The mode is the `.search-by` radio pair (Name / National ID); switching clears the box. The count is
  `.results-summary` ("There is 1 participant that matches your search."), the results `.participants-list .item`.
  In the Participant Directory (`#persons/directory`) `.participants-list .item` matched nothing (PR #2740): pick the row as `.item.participant-view` with the name.
  Results land about a second after the last key (debounce plus the device query). National ID matches the start of the ID.
- Search results and Participant Directory rows open through their `span.action-icon.forward`;
  the row itself is not clickable. The edit pencil (`span.action-icon.edit`) is on the person
  page, as is "Add Child" (`div.add-participant-icon-wrapper`).
- Participant Directory: main menu `.icon-task-participant-directory` → `#persons/directory`, `input.search-input`. The Relationship page
  (`#relationship/<id1>/<id2>/<origin>`) has `label.relationship-selection` radios; `qa.state().choices` shows the chosen one as `(x)`.
  `page.goBack()` reaches a page through the URL, not through the in-app entry. The tablets have no Back button (user, closing B-544),
  so a row built on `page.goBack()` tests no real path: open pages through the in-app arrow and buttons, unless the issue's own steps name Back (#2746).
- Relationship page controls: Save `.save-buttons button.ui.button.primary.fluid` (`loading disabled` while a save is on its way), Cancel beside it,
  the failed-save banner `.ui.warning.message` ("Error contacting backend"), back arrow `.link-back` → the first person's page. The save
  result is held per first person in memory only, so a reload clears it. A successful save goes to the first person's page even when the
  nurse has meanwhile opened another pair.
- Save buttons: `button.ui.fluid.primary.button` with class `disabled` or `active`; the
  `disabled` attribute is never set, so read the class. Greyed is `rgb(204, 204, 204)`, `active` `rgb(18, 121, 198)`; a plain one is light `rgb(6, 185, 255)`. Buttons from `viewEncounterActionButton`
  (prenatal Next Steps › Next ANC Visit) carry neither class when pressable — only `disabled` means off.
- Task tabs (`.link-section`): the active tab never carries `completed`, even when it is
  done (`not isActive && isCompleted`); read the task counter for the open tab instead.
- Yes/no inputs: the chosen side is `input.checked` inside `.form-input.yes-no.<name>`; the
  label never gets an `active` class.
- The treatment review's "How many doses?" select has no `form-input` class, so `qa.form().selects` misses it: read `.ui.form select`.
- The out-of-range warning covers the page with a dimmer; its Close button is the only
  in-app way out, while browser Back goes around it and leaves the warning standing.
- End Encounter is `ui fluid primary button` + `disabled` until the mandatory activities are
  done, then `active`. Acute Illness and Antenatal then ask in an in-app "END ENCOUNTER?" modal
  (CANCEL / CONTINUE); Well Child and Home Visit end without one. None of these are native
  dialogs. Ending an antenatal visit lands on the main menu.
- Keyboard activation: `locator.focus()` then `page.keyboard.press('Enter')` (or `' '`) fires a click (`detail` 0) on any button, the `disabled` class does not stop it; only a missing handler does.
- A disabled button inside `div.actions` cannot be hovered (`.actions` takes the pointer), so
  `qa.click` on it times out: hover with `{ force: true }` to show it on video, and read its class.
- Date of birth: open `div.date-input.field`, set YEAR (it rebuilds the MONTH list), then
  MONTH, click the day, then the popup's SAVE — the day click alone does not close it.
  `h.common.setDate` does this.
- Photos: the widget is a Dropzone (`#dropzone`), not a camera. Give it a file with
  `setInputFiles` on its hidden input, `input.dz-hidden-input`, which sits on `body`, not inside `#dropzone`; the thumbnail turning into a `/cache-upload/images/<id>`
  URL means it took.

## Registration

- The nurse's form has the address cascade (Province → District → Sector → Cell → Village)
  and Registering Health Center; the CHW's form has no address section.
- Fields depend on the date of birth: "Mode of delivery" appears for a child, "Level of
  Education" / "Marital Status" for an adult. Set the date first.
- Without an encounter: Participant Directory → REGISTER A NEW PARTICIPANT (`#person/directory/new`, `.page-person-create`); Save is
  `button.ui.button.primary.fluid` and lands on `#person/<uuid>/directory`. The name inputs take any character, emoji included.
- Contact inputs are `fieldset.contact-info input[type=text]`: own phone, spouse name, spouse phone, next-of-kin name, next-of-kin phone
  (Rwanda adult; a child has next of kin only; other sites have neither section). The edit form shows the stored values.
- Since #2644 the server keeps letters of any alphabet, accents, digits, spaces, apostrophes, hyphens and underscores in the four names and removes the rest.
  A first name of only removed characters is stored empty, title "<second name> " (B-678).
  With PR #2666 an edit to such a name leaves the stored name, and the tablet shows it again after the next sync; a new person gets no first-name value.
- Participant Directory: `.icon-task-participant-directory` → `input.search-input` → `.item.participant-view` (name in `h2`) → `.action-icon.forward` → person page →
  `.action-icon.edit` opens the edit form. The three phone boxes take digits only.
- The local Rwanda Province list is the blank option plus Amajyaruguru, Iburasirazuba, Umujyi wa kigali; Amajyaruguru's districts are Gakenke and Rulindo.
  The address lists come from the site the device stores; since #2571 they are built at app start, and rebuilt when a general sync brings another site.
- Address values: Amajyaruguru 2755 → Gakenke 2756 → Coko 2803 → Mbirima 2809 → Akanduga
  2810. Nyange HC is nid 4, uuid `725a9a6f-ded6-5e94-b914-94a221d2ba93` (Muhondo nid 5, `b6b0a893-…`); a
  record's `shard` on the device holds that uuid.
- `registerAdult` names everyone `E2ETest <firstName>` (Drupal title "secondName firstName").
  A nurse's registration takes the first option at each address level: Amajyaruguru →
  Gakenke → Busengo → Birambo → Birambo.
- Demo data: 86 persons, all with a migration photo; their national IDs are 16 digits starting `119`; demo children are born in 2022, too old
  for head circumference or the newborn exam — register a newborn for those.
- **Editing a demo person needs Level of Education and Marital Status**, which the migration
  left empty; the form refuses to save without them.
- National ID: Rwanda's field is a number input and accepts 16 digits only. Burundi's is free text, so letters,
  `/` and `-` need the Burundi site, or a server edit (`field_national_id_number`, reaching `shards` `national_id_number` on
  the next sync). Once the field holds more than 13 characters, Save warns "National ID … is already assigned to patient
  …" (CANCEL / CONTINUE) when a stored ID starts with it.
- A stored ID longer than 16 digits lets the Rwanda site reach "the typed ID only starts a stored one": set `field_national_id_number` to 17 digits on the server
  (`node_save`; a trailing space is kept too, on the server and in `shards`), sync, and type its first 16. The warning shows the stored ID and the holder's name.
  The check's results come sorted by label; before #2682 the warning named the first of them, since then only a person whose ID is the same (case and outer spaces ignored).
- The national ID check is a device request, `/sw/nodes/person?national_id_contains=<id>&range=500` (`context.on('request')` sees it), one per digit from the 14th.
  Since #2668 only the create form sends it, again after each sync that brings a person, and Save is grey (`disabled`) until it answers; before, any text field over 13
  characters sent it, on the edit form too. Hold or fail its answer with the device-answer hook (Device, sync and local data); calling the request's `error` listener makes it fail.
  Rwanda's Save with 14 digits answers "national_id_number should contain 16 characters". The form from an Antenatal search is `#person/antenatal/new`.
- Since #2689 the device's national ID search puts people with exactly the typed ID (case ignored) into its 500 results before filling the rest with longer IDs. The search box takes letters
  on any site, so a Rwanda run can check this with people added on the device: `dbSync.shards.bulkPut` of copies of a person row, each with a new `uuid`, `label`, `name_search` and
  `national_id_number` (nothing uploads them; a fresh profile drops them). Develop returns the first 500 in index order, so upper-case IDs push out a lower-case exact one. With digits only the exact ID is always first.
- Burundi registration: Second Name comes first; the address is Province → Commune → Zone → Colline → Sub-Colline. A
  CHW's registration fails there ("cell/district/… is a required field"): the local villages are Rwandan. Use the nurse.
  `registerChild` and `createChildAndStartWellChildEncounter` select the Rwandan labels (District, Sector, …), so walk the Burundi
  labels with `h.common.selectByLabel(page, label, 1)`; the first option at each level saves. "Health Center:" still lists Nyange.
  The nurse's Participant Directory form there: Second Name, First Name, National ID (a text input), HIV Status (an adult too), Level of Education,
  Marital Status, Province (Burunga, Bururi, Rumonge) → Commune → Zone → Colline → Sub-Colline, Telephone Number. The Rwanda demo people stay on the device.
  The duplicate warning names the stored ID, not the typed one ("National ID BU-12345 …" after typing `bu-12345`).
- A Save that is grey (`disabled` class) takes no Playwright click; tap it as a person would: `hover({ force: true })`, then `page.mouse.click` at its box centre.
- **Person edit form** (person page pencil, `#person/<uuid>/edit`): a select is greyed out (`select-input disabled`, pointer events off) while the
  level below it holds a place, and the health centre always is once set, so a nurse cannot clear it on edit. To change an adult's address: blank
  Village, then Cell, and so on up. A child's Village is locked on edit, so a child's address cannot change there. A saved edit lands on `#person/<uuid>/directory`.
  To move an adult within her cell, one `selectOption` on Village is enough (Mbirima: Akanduga, Burengo, Bushyama, Matovu, Mbogo, Murambi, Rwahi, Shyunga).
  A CHW's edit form has no address, so on a CHW tablet only the nurse, signed in on it, can change one; a server edit of `field_village` and a sync does it for a child.
- Form errors: an erroneous select gets class `error` (red border); after Save, `.ui.error.message li` lists "<field> is a required field"
  (`health_center` for the health centre). The box sits under SAVE, below the fold. Add family member's form is `#person/directory/new/<parent uuid>`;
  its Save creates the person before the Relationship page opens.
- Busengo's cells: Birambo 2758 (village Birambo 2759), Butereri 2763 (villages Buhuga 2764, Butereri, Gasakuza, …).
- **A stored place missing from the address list**: set `field_village` on the server (`entity_metadata_wrapper` save) and sync. The edit form then
  shows Village blank and Cell open. A save stores the name lower-cased after the first letter (`Qa2556Lost` → `Qa2556lost`), on develop too.
- Person address on the server: `field_province`, `field_district`, `field_sector`, `field_cell`, `field_village` (names), `field_health_center`
  (nid); `node_revision` rows count the saves.
- An address edit propagates to children only if each child is loaded: open the child's own
  person page first, then go back and edit the parent.
- Saving a group, Nutrition, Well Child or Family Nutrition photo also sets the **person's** photo, server-side
  (`HedleyRestful*Photos`; prenatal does not). Re-read a person's photo fid after any photo activity before asserting on it.
  PR #2565 keeps the person's photo when the record arrives without an image, and logs "Photo measurement … was saved without a photo".
- A person's photo history: `field_revision_field_photo` joined to `node_revision` by vid shows each revision's fid (empty = cleared).
- A photo measurement is deleted on the server only: the Deleted box (`#edit-field-deleted-und`) on its admin edit form (`/node/<nid>/edit`, `#edit-submit`), or the nightly
  `hedley_admin/scripts/delete-duplicate-measurements.php` (no options; it sweeps every local duplicate, keeps the highest vid, ~3 s). Neither needs super user mode.
  The tablet has no delete screen, and the upload handler ignores `deleted`. Since #2623 such a deletion chooses the person's photo again, or clears it.
- The person page (Participant Directory → forward arrow) shows the photo as `.registration-page.view img.photo-participant`, or `span.icon-participant` when there is none;
  the device's person row holds its URL in `photo` (null when none). A changed photo shows after one sync.
- A child can have a group session, a Nutrition and a Standard Pediatric Visit photo on one day: register mother and child in the session, then open each individual
  encounter through its search. A duplicate measurement is built on the server: clone the node with a new `field_uuid` and file, then `hedley_restful_copy_photo_to_person($nid)`.
- **GPS** (flag `gps_coordinates`, on locally): create and edit forms show a "GPS Info:" section.
  With a fix it reads "GPS Location: <lat> , <lng>" plus a Save GPS Location checkbox
  (`fieldset.gps-info input[type=checkbox]`); without one, only the heading. The registration
  helpers never tick it.
- No screen shows a person's stored coordinates: read `latitude` / `longitude` on the person's
  `shards` row, or `field_latitude` / `field_longitude` on the server. The server ignores
  `save_gps_location`, so a downloaded person always has it false.
- A nurse's Add Child: the child form takes the parent's address. On the relationship page,
  Save stays disabled until "Add to Group..." has a value (at Nyange: Nyagne II, Nyagne III, Nyange I; from a group session only that
  session's group, already chosen). The nurse's save POSTs `pmtct_participant` (the group membership) first, then `relationship`.
- A CHW's Add Child: Participant Directory → mother → Add Child → REGISTER A NEW PARTICIPANT → `#person/directory/new/<mother uuid>`;
  Save posts the person and opens Create Relationship ("is the parent of" / "is the caregiver for"), whose Save needs only that choice.
  That save also puts the child in the village's CHW group ("Akanduga at Mbirima CHW group"), ending at birth + 26 months.
- Child birth-date pickers: a group session's Add Child (FBF, PMTCT) runs from the day after 26 months ago to today since #2592; ACHI and Sorwathe from 13 years
  ago plus one day. Child Scorecard runs from the day after 2 years ago to yesterday. Its Save opens `#child-scoreboard-participant/<uuid>` even for a child its search leaves out.
- A group session's Add New Participant search, and the mother's Family Members forward arrow, take a child under 26 months (FBF, PMTCT, CHW group); ACHI takes any age.
- Group membership on the server: `pmtct_participant` with `field_person` (child), `field_adult`, `field_clinic`, `field_expected` (start in `value`, end in `value2`; NULL for ACHI).
- Linking existing people: Participant Directory → adult → `div.add-participant-icon-wrapper` → type the child's name → the result's
  `span.action-icon.forward` opens the Relationship page. One adult and three children by the registration helpers took about 20 s.
- Failing or holding a relationship save: wrap `XMLHttpRequest` POSTs to `/sw/nodes/<type>` (`installSaveControls` in
  `client/e2e/group-session-save-button.spec.ts`). Fail `relationship` and `pmtct_participant` together, or each failed attempt still
  leaves a group membership behind. The page shows the network-error banner.
- Person page: "Family Members:" lists each relative as "<name> (Child)" / "(Parent)", then "Add Child" (adult) or
  "Add Parent or Caregiver" (child), opened by `div.add-participant-icon-wrapper`. It leads to
  `#relations/<uuid>/<origin>`, headed "ADD FAMILY MEMBER FOR <NAME>". That search shows only the other age group
  and leaves out people already related. Result names: `.participants-list .item .details .ui.header`.
- The people search by origin: `#relations/<uuid>/<origin>` with a person, `#persons/<origin>` without; origins `directory`, `family-nutrition`,
  `session-<uuid>`, `prenatal-next-steps-<date>-<encounter uuid>`. No button opens `#persons/family-nutrition` or the newborn-enrolment search: use the address.
- In Family Nutrition the mother's page has Continue (`.register-actions button`) → `#family-nutrition-participant/<uuid>/participants-page`; its Back returns to her page.
- A child linked to a mother on the server: `h.familyNutrition.addChildViaDrush(motherFullName, …)`. It stores
  mode of delivery `svd`, which jams sync (pitfalls); set `svd-no-episiotomy` before the next sync.
- WhatsApp report (flag `report_to_whatsapp`): "Send via WhatsApp" on a progress report → consent
  Yes → "Is this the correct number?" (only when the profile phone can receive a report; No) → number → Continue →
  "update the patient profile?" Yes patches the person's phone → sections → confirmation → Send →
  "Success…" → CLOSE. The NCD report has the button as soon as a visit starts (Reports tab → Progress Report).
- The dialog is `.modal.send-via-whatsapp`; the number field `input.phone-number` beside a country `select`.
  Section checkboxes: click the `input` inside `.ui.checkbox`; it covers the label.
- With no phone on the profile the dialog goes from consent straight to the number. After the sections step the page behind the confirmation shows only
  the person details and the ticked panes. The screenshot step logs 404s for `/images/…` and fonts, on develop too.
- The sent image is the body of the POST to `cache-upload/screenshots/…`; catch it there. On develop the person's own photo is never in it;
  with #2797 it is, and so are Progress Photos (antenatal, needs pregnancy dating before the Photo activity shows).
- The photo field keeps a PNG as PNG and turns a GIF into a PNG. The server names an uploaded PNG `.jpg` and serves it as `image/jpeg`, but the bytes stay PNG.
- "First Antenatal Encounter" opens the same day's visit again while it is open, also after a change of build; no second visit is made.
- The screenshot step reads the stylesheets again. Holding `semantic.min.css` back 1.5 s, in a `window.fetch` wrapper or the request,
  gives the wrong font on every develop send (child report 340 px high, not 374).
  In child, NCD and tuberculosis reports it is 15 % darker than the screen; in antenatal and acute illness ones it is not.
- Acute illness report icons: diarrhoea with fever gives the referral form and vehicle; without fever it gives ORS and zinc (cup, pills).
- Send queues the report in IndexedDB `whatsAppUploads` (`phone_number` as sent, with country code);
  after upload it is a server `whatsapp_record` node (`field_phone_number`, `field_person`).
- Progress report → See Lab Results: rows are `.lab-results .entry`; the arrow `.icon-forward` opens the page behind a dipstick or lipid panel row.
  A report left on Lab Results opens there again within the session, with no See Lab Results button.
- Long dipstick results are asked in this order: protein, pH, glucose, leukocytes, nitrite, urobilinogen, haemoglobin, ketone, bilirubin.
  Every result form asks for all its results; a missing one needs a server edit and a sync.
- A lab technician has no Clinical card, so `h.common` waits for it in vain; go to `/#` and wait for Case Management instead.
- A person's phone is `field_phone_number`; set with drush (`entity_metadata_wrapper`), it reached the
  tablet on the next `syncAndWait`.

## Encounters: what the helpers do not tell you

- Prenatal Laboratory: Random Blood Sugar is the last tab; performed today Yes → Point of
  Care → before meal → the mg/dL input appears. NCD Laboratory tabs: Random Blood Sugar,
  Creatinine, Urine Dipstick, HIV, Liver Function, Lipid Panel, HBA1C. Its Random Blood Sugar
  asks performed (`test-performed`) → `immediate-result` (Point of Care / Lab) →
  `patient-fasted` → `test-performed-today`; Lab ends on "update test results via case
  management". NCD HIV: known positive No → performed Yes → performed today Yes → result select; Positive adds `hiv-program` (5 tasks).
  Creatinine: performed → performed today, always to the lab. Urine Dipstick: performed →
  performed today → Short Dip / Long Dip. No reveals five why-not reasons. `completeLaboratory` answers
  every tab; to send only some tests, drive their tabs by hand and leave the rest unanswered.
- NCD recurrent Lab Results: Random Blood Sugar `.form-input.measurement.sugar-count`; Creatinine
  `creatinine-result` and `bun-result` (1 and 15 bring no Next Steps); Urine Dipstick three selects
  (protein, pH, glucose). The last result returns to the recurrent encounter page ("To Do (0)",
  LEAVE ENCOUNTER → Case Management). RBS 250 offers Next Steps (Medication Distribution);
  `completeRecurrentNextSteps` saves it. Lab Results stays openable from Completed, where a
  result can be saved again unchanged.
- NCD Next Steps appears only after every other activity offered is saved — Laboratory and, for a
  woman of child-bearing age, Family Planning included — even when a lab result already diagnoses. Its
  Medication Distribution names the diagnosis: "This patient has Diabetes with glucose … of
  250 mg/dL". The encounter's diagnoses are `field_ncd_diagnoses` (`diabetes-recurrent`).
- NCD Laboratory has a Pregnancy tab for a woman; `known-as-positive` Yes makes her pregnant. Sending only the blood
  sugar to the lab (performed Yes → Lab → fasted No → today Yes) and the other tabs "not performed" with the first reason
  leaves Next Steps ready; the NCD Labs entry is listed at once, and the visit can be left open while results go in.
- NCD Referral: the visit and its lab-results phase share one `ncd_referral` record and one Medication Distribution record.
  A pregnant woman with any hypertension stage is referred to ANC services at the visit; anyone else with stage 3 (or
  hypertension plus diabetes) to the hospital. The lab-results phase refers to the hospital when the result finds diabetes
  (250) beside hypertension. Server: `field_referrals` (`hospital`, `hospital-referral-form`, `anc`, `anc-referral-form`,
  `anc-accompany`), `field_reasons_for_non_referrals` (`anc-client-refused`). ANC Yes adds handed-form and accompany questions.
- Stage 3 Medication Distribution says "choose two", yet Methyldopa alone plus the return question gives 2/2 and Save on, on develop and PR #2601 alike; a pregnant woman gets Methyldopa only.
- Since #2601 `ncd_referral` also holds `field_phase_recorded` (`initial` / `recurrent`), as the prenatal record does. The lab results Referral then opens the hospital question unanswered after a first-part hospital answer.
  The progress report's hypertension line reads that shared record, so after a lab results answer it shows that answer; the diabetes line never carries a referral phrase.
- Lab results phase kept reachable: send blood sugar and creatinine to the lab, enter only the blood sugar. NCD Labs keeps the entry (creatinine owed), and Next Steps still appears.
  `completeLaboratory(page, { performTests: true })` sends every test to the lab, which does the same; a recorded stage 3 first part then takes about 90 s.
- Since #2631 a changed Referral answer (NCD, antenatal nurse, CHW Send to Health Center) keeps only its own follow-ups: Yes drops the place's reason, No drops "form handed"
  and "accompanied", and "Why not?" opens unanswered. A develop-saved record holding `hospital` with a reason shows that reason ticked on develop when changed to No.
  Stage 2 (165/105) has no first-part Referral; a lab results 250 then asks the hospital. Fixture scripts: register, helpers, a lab filler, ~50 s per first part.
- When the last lab result leaves no Next Steps, the NCD Labs entry closes, so the lab-results page cannot be reopened from Case Management;
  read its saved answers on the server or through the visit's own Next Steps. With #2723 a last result that brings Next Steps keeps the entry,
  on its expiry date, until they are saved; develop closed it with the result, though not when an earlier result had already stored the diagnosis.
- NCD fixtures without the full visit (~12 s unrecorded, ~27 s recorded): start the visit, Examination › Vitals, back, then only the wanted Laboratory tabs; leave the
  rest To Do. 165/105 or 150/95 gives the hypertension. Next Steps after the results: 250 medication; hypertension + creatinine 2 or urine protein +1 referral;
  a first 150/95 + creatinine 2 both. A later NCD visit does not offer Creatinine, Liver Function or Lipid Panel within 12 months of the last one; Urine Dipstick it does.
- NCD Lipid Panel result: select `unit-of-measurement` first, then `total-cholesterol`, `ldl`, `hdl`, `triglycerides`.
- NCD HBA1C tab: `got-results-previously` Yes → `.form-input.date` → `hba1c-result`; No shows the hospital referral. Save opens the first test still to do. With #2768 it accepts 2 to 20 % (popup `hba1c-out-of-range`).
  A test 6 or more months old at its visit is stored as `to-be-done-at-hospital`, with its date and result. A later visit skips the question once an earlier test is stored as `run-previously`.
- NCD progress report: charts are `.patient-progress .chart-section`; "See Lab Results" is `.labs .ui.primary.button` (a div), its rows `.lab-results .entry`, a test's history `.lab-results-history`.
  One HBA1C result is recorded per visit, so a chart needs a visit per point: set `qaDateOffset` to a new day for each visit.
- The NCD participant page's "NCD Encounter" reopens today's open visit only once the person's encounters have loaded
  (see pitfalls); right after a full load it starts a second one.
- Acute Illness laboratory (nurse, initial encounter): the COVID rapid test is offered only
  while there is fever with respiratory symptoms (or two or more general ones) **and the
  malaria RDT is not positive** (`covid19SuspectDiagnosed`). Turning malaria Positive takes
  the COVID tab away. "Currently pregnant?" follows a positive result, only for a woman of
  child-bearing age. Saving either test re-diagnoses, with an assessment dialog (CONTINUE).
- CHW adult acute illness, Headache + Cough / Nasal Congestion / Sore Throat, RR 32, 37.0 °C: the
  **Acute Findings** save (last Physical Exam tab) diagnoses, not Vitals. It shows "Assessment:
  Suspected Uncomplicated Pneumonia" over the encounter page; Prior Treatment is still To Do. The
  device row (`acute_illness_encounter`) holds it as `acute_illness_diagnosis: ri-uncomplicated`.
  The progress report's Assessment section and the Patient Record read this stored value; the
  encounter header computes it from the measurements.
- **Acute Illness, more encounters on one illness the same day**: no backdating is needed. On the participant page, Existing Acute Illness → the illness button opens the role's open encounter, or starts one numbered next for the day
  (a nurse while a CHW visit is still open; a CHW once their own visit has ended). An illness is listed only once an encounter carries a diagnosis other than Fever of Unknown Origin or TB Suspect.
- Adult nurse encounter, Cough + Nasal Congestion, RR 18, 37.0 °C, no acute findings: the Physical Exam save gives "Simple Cold and Cough" (`cough-and-cold`). Ending a CHW encounter lands on the main menu.
- **Correcting an Acute Illness diagnosis** (nurse or CHW, child of 24 months, 37.0 °C, Cough): Vitals respiratory rate 25 gives a cold, 45 gives pneumonia. Reopen Physical Exam from the Completed tab and save the other rate.
  The assessment popup's CONTINUE opens Next Steps. Correcting the temperature to a fever clears the diagnosis and offers Laboratory; a positive malaria test then diagnoses malaria.
- Medication Distribution, stored: lemon juice or honey No is `none` in both fields; any other No is a reason, `<medicine>-<reason>`. A medicine given for an earlier diagnosis stays in the record.
- To reopen today's open visit: Existing Acute Illness → the button "First Acute Illness Encounter <diagnosis>". The last button there is Record Acute Illness Outcome. A nurse can start a follow-up the same day, once the first visit is ended.
- Completion report, Acute Illness: the row for Send to Health Center or Hospital is "Referral" (`q` in the stored completion data; Medication Distribution is `p`).
- Simple Cold and Cough, CHW adult (Cough + Nasal Congestion, RR 18, 37.0 °C): diagnosed at the Physical Exam save, no Next Steps, End straight away. A nurse's child of 5 or 6 months with the same answers: the Physical Exam save opens Next Steps behind the popup (lemon juice Medication Distribution, Follow Up), so `completePriorTreatment` cannot run until that is done.
  The nurse's child of 11 months (RR 42) and of 59 months (RR 35) does the same; a 6-year-old (RR 25) gets no Next Steps, like the adult: Prior Treatment, then End.
- Two visits of one illness across a birthday (~30 s a visit): `registerChild(… { ageMonths: 12 | 60 | 72 })` keeps today's day, so the birthday is today. First visit with `qaDateOffset` −1 day
  (every-call Date hook, The QA driver), ended; offset 0, wait 12 s, Existing Acute Illness → Subsequent. A nurse's subsequent Physical Exam has Vitals, Core Exam, MUAC (6–59 months), Nutrition (under 5);
  a child's Vitals also asks heart rate (Save off at 2/3 without it). A subsequent visit at 37.5 °C adds Laboratory to To Do.
- A nurse opening a CHW's illness: Existing Acute Illness → button "Subsequent Acute Illness Encounter / CHW Referral / <diagnosis>" starts a `nurse-encounter` (a first visit: Symptoms, Physical Exam, Prior Treatment, Laboratory), not a subsequent one.
- Diagnosis labels: `DiagnosisMalariaUncomplicatedAndPregnant` shows the same words as plain uncomplicated ("Uncomplicated Malaria" / "Malaria without Complications"); the stored value (`malaria-uncomplicated-pregnant`) is the only place that tells them apart.
- Acute Illness encounter page: header `.ui.basic.segment.head h1` ("Acute Illness Encounter" for a first visit, "Subsequent Acute Illness Encounter: <diagnosis>" for a follow-up), `.diagnosis-wrapper .diagnosis`, cards `.card .icon-task-<activity>`.
  An ended encounter's page is reached only through browser Back. The device row `acute_illness_encounter` holds `sequence_number`, `ai_encounter_type` (`chw-encounter` / `nurse-encounter`) and `acute_illness_diagnosis`.
- Acute Illness Prior Treatment: yes/no inputs `fever-past-6-hours`, `malaria-today`,
  `malaria-within-past-month`. A Yes reveals "Do you feel better after taking this?" as
  `<question>-helped`.
- Acute Illness COVID test "Why not?": the first option is Administered Previously (`administered-previously`), which `completeLaboratory(… covidTestPerformed: false)` ticks.
  Nurse adult, Fever + Cough + Nasal Congestion, 38.5 °C, malaria Negative, COVID not performed: "COVID-19 with signs of Pneumonia", Next Steps Contact Tracing, Medication
  Distribution, Follow Up. Changing COVID to performed Negative re-diagnoses Fever of Unknown Origin, with Next Steps Refer to Hospital only (the nurse's hospital referral form).
- Contact Tracing (that COVID-19 fixture's first Next Steps tab, `.ui.form.contacts-tracing`): ADD CONTACT → `input.search-input` → after any text,
  "Register a new contact" opens a contact form with its own Province → Village selects. Nothing is stored until the form's Save.
- CHW follow-up after a Coartem first visit, condition not improving + Respiratory Distress, no malaria test: Treatment Review (`.icon-task-ongoing-treatment`), then Next Steps
  Send to Health Center, Health Education, Follow Up. A page keeps a form's dirty flags after its save, so reload before reopening a saved form to see what a later visit sees.
- A saved activity is reopened from the encounter's Completed tab (`#completed-tab`), then
  its `.icon-task-<activity>` card.
- NCD Medical History (card `icon-task-history`, first visit only) has five tabs: Co-Morbidities, Medication History, Social History
  (`icon-social`), Family History, Outside Care. In Social History, alcohol Yes reveals
  `.form-input.number.beverages`, smoking Yes reveals `.form-input.number.cigarettes`.
- **Outside Care** (`.ui.form.history.outside-care`): NCD first visit's last Medical History tab, a later NCD visit's own OUTSIDE CARE card (`icon-task-outside-care`),
  and the only History tab of a later antenatal nurse visit. Questions `seen-at-another-facility` → `given-new-diagnosis` → diagnosis boxes, `planned-follow-up`,
  and `given-medicine` once a ticked diagnosis has medicines (Malaria, hypertension, Syphilis, anemia, HIV). With medicine Yes, the first Save opens the medicine
  list ("< Back" / "Save"; Malaria: Quinine, Coartem). Server `ncd_outside_care` / `prenatal_outside_care`: `field_outside_care_signs`,
  `field_outside_care_medications` (`coartem`, `methyldopa-2`, `none`), `field_medical_conditions` / `field_prenatal_diagnoses`.
  Signs: `seen-at-another-facility`, `given-new-diagnoses`, `given-medicine`, `follow-up-with-specialist`; a plain No stores `none`. A medicine's box reads "Coartem: 4 tablets by mouth 2x a day for 7 days".
- The NCD first visit's Outside Care tab opens without saving the four tabs before it (~15 s with registration); its Save moves to Co-Morbidities and Medical History stays under To Do.
  Since #2660 a Yes tapped again keeps the answers below it, and a No also clears the medicines and the follow-up (develop: each tap, Yes included, emptied the answers below).
- `completeMedicalHistory` saves Outside Care as "not seen elsewhere". Before #2674, once such a record existed, a changed answer opened the questions below it as No, and
  the medicine list counted as done with nothing ticked (1/1, Save on); a first-time form reads 0/1 with Save off.
  Since #2674 a saved answer shows only under a parent saved as Yes, a No then Yes leaves everything below unanswered, and a diagnosis tick that brings or removes
  "medicine given" asks it afresh. Before it, the last ticked diagnosis or medicine of a saved record could not be unticked (the saved one came back).
- NCD Outside Care boxes: Neuropathy, HIV, Rental Complications, Malaria, Tuberculosis, Hypertension, Hepatitis B, Syphilis, Eye Complications, Anemia, Pregnancy, Diabetes, Other.
  Hypertension's medicines: three Methyldopa doses, Carvedilol, Amlodipine, None of these. Diabetes asks for no medicine. One saved record serves a
  save-unchanged row and then a change row; ten such rows on both builds, with fixtures, took about 25 minutes.
- Later-visit fixtures for Outside Care (~25 s each): antenatal — first visit with Pregnancy Dating only, upload, `backdatePrenatalEncounter(name, 14)`, sync twice,
  reload, Subsequent Antenatal. NCD — start a visit, leave, upload, `backdateNCDEncounter(name)`, sync twice, reload, NCD Encounter starts the later visit.
- The antenatal progress report lists an outside-care diagnosis as "Malaria - diagnosed by outside care, treated with Coartem, added to patient record on DD/MM/YYYY":
  Malaria under `.medical-diagnosis`, Pregnancy-induced hypertension under `.obstetric-diagnosis`. Since #2631 it reads "no treatment administered" unless
  the record says medicine was given.
- Labs history: on a subsequent prenatal encounter, Laboratory shows only the History task
  while earlier labs are pending; each row's UPDATE opens `#prenatal-labs-history/...`.
- Light prenatal lab fixture: Pregnancy Dating + Danger Signs + Laboratory is enough for diagnoses and an ANC Labs entry; the visit can stay open. `completeLaboratoryNurseForLab(page, { hivPointOfCareNegative: true, onlyTabs: ['Partner HIV', 'HIV'] })`,
  `.icon-back`, then `completeLaboratoryNurse(page)` answers the rest No (~30 s with registration).
- Partner HIV result forms (Lab Results, labs history, visit point of care): `.form-input.yes-no.partner-taking-arv`, then `partner-surpressed-viral-load` after Yes; both sit below the 1024 px fold.
  A result entered through labs history stores `partner-hiv-recurrent` on the earlier visit the test belongs to.
- Since #2751 a partner HIV test not performed stores `field_hiv_signs` empty (before: `none`, or the stale ARV answers). A Negative one, one sent to the lab, and the woman's own test still store `none`.
- Next Steps → Health Education, HIV questions: `.form-input.yes-no.safer-sex-hiv` and `.partner-testing`. They need the woman's own HIV result; without one, or with nothing else to teach, the section or the whole tab is absent.
- A partner Positive from Lab Results with the woman Negative opens the discordant partner popup, and Next Steps there has Medication Distribution (TDF + 3TC) only.
- Prenatal HIV PCR is offered only at a visit after one where HIV was found positive (or known
  positive). Its question "Are there less than 20 copies/mm3?" is `.form-input.yes-no.hiv-level-undetectable`;
  No shows the input `.form-input.measurement.hiv-viral-load`. Partner HIV, HIV and HIV PCR tabs share
  one icon, so pick tabs by text. A sample sent to the Lab makes Next Steps end with Wait → Pause
  Encounter, back on the main menu.
- Labs history rows are `.history-entry` (name, date, and an `.action` reading UPDATE). Random Blood Sugar is listed
  as "Blood Sugar". A result entered there is reported to the current visit's `past_prenatal_diagnoses`, and its report
  reads "<diagnosis> - diagnosed on <date> as a result of entering lab results from past encounter".
  The Blood Sugar result page shows the test date and `.form-input.measurement.sugar-count`; after its Save, with no other pending entry,
  the History tab goes and Laboratory shows that visit's own tabs, with no "updated all results" question. 250 → hospital Referral in Next Steps.
  Blood sugar is not offered at the visit diabetes was reported to, but is offered again at the next visit.
  Since #2551 a diabetic result at a later visit (point of care, or Lab Results the same day) adds no new diabetes and no Referral once diabetes was reported to an earlier visit.
  The same-day Lab Results route then returns to the recurrent page, whose To Do shows a greyed Malaria Prevention on every build.
- The labs history result page is `#prenatal-labs-history/<today's visit>/<earlier visit>/<test>`; Hemoglobin's input is `.form-input.measurement.hemoglobin-count input`.
  Light fixture (~60 s recorded): clock 14 days back, First Antenatal, `completeLaboratoryNurseForLab(page, { onlyTabs: ['Random Blood Sugar'] })`, upload, clock to 0, `backdatePrenatalEncounter(name, 14)`, sync, reload.
  No Pregnancy Dating is needed. The result is stored on the earlier visit's record, with today as `date_measured` and today's visit as `originating_encounter`, on develop too.
  Since #2620 its Save stays on today's Laboratory; before, a finished earlier visit's progress report opened. Hemoglobin 6 stores `severe-anemia` on the earlier visit, with no prompt.
- A first visit counts as finished only when every To Do card is saved, with Healthy Start also Ultrasound, Malaria Prevention and Photo (`openActivity(page, 'prenatal', 'photo')`,
  wait, `uploadTestPhoto`, `saveActivity`). Then any re-saved Vitals or lab tab opens its progress report. At 16 weeks the chain ran in ~100 s, 185 s recorded.
- Malaria Prevention not saved at the visit is a card on the lab results page (`.icon-task-malaria`, one yes/no). Lab results end, and the report opens, only once it is saved too;
  a vitals recheck saved last opens the report as well. A light first visit with 145/95 lists "Vitals Recheck" in ANC Labs.
- A measurement downloaded while a visit page is open does not move the nurse to another page, on develop too.
- Lab history's "Have you updated all results…?" Yes completes the History task even while entries are still pending. The earlier visit's ANC Labs entry then stays open, and its Lab Results still lists the reported test's tab.
- A progress report lists the reported diagnosis ("… as a result of entering lab results from past encounter") and each earlier visit's own stored diagnoses ("Diabetes on 01/11/2026 - no treatment recorded"), so it shows what an earlier visit stored.
- A Pregnancy Dating save sends two requests together: the LMP (POST, PATCH when corrected) and a PATCH of the
  pregnancy (`individual_participant`) setting its EDD. The visit header shows EDD and EGA; reopen the form from
  Completed to correct it, which sends both again. Backend EDD: `h.common.queryPregnancyEdd(name)`.
- Prenatal History → Obstetric is in two steps. Step 1 holds the counts
  (`.form-input.number.<term-pregnancy|preterm-pregnancy|stillbirths-at-term|stillbirths-pre-term|abortions|live-children>`).
  If every count is 0 and the patient is currently pregnant, the button reads Save and step 2
  (`.form.history.obstetric.second`) is skipped; otherwise it reads Save and Next. `completeHistory`
  only enters fixed counts, so other answers are filled by hand. History stays in To Do until
  Medical is saved, and stays editable until the encounter ends.
- A nurse's prenatal diagnoses are recomputed on every save once Danger Signs is done. The
  preeclampsia-risk diagnoses also need EGA ≥ 12 weeks; age under 18 or 35+ on a first pregnancy
  gives Moderate Risk on its own, so use age 25. These diagnoses raise no popup: read them on the
  progress report.
- Aspirin is given in Next Steps → Medication Distribution ("Administer: Aspirin (150 mg)"), once a
  preeclampsia risk is diagnosed. Next Steps shows only after every activity but Malaria Prevention,
  Photo and Ultrasound is saved. `completeHistory` overwrites obstetric counts, so a first pregnancy
  needs Obstetric (all 0) and Medical filled by hand. Medication's Calcium tab starts at 14 weeks, Mebendazole at 24.
- Medication tabs: `.link-section .icon-activity-task.icon-<mms|fefol|folate|iron|calcium|mebendezole>`, each one yes/no; No adds reasons
  (the first is Lack of stock). Fefol given hides Iron and Folate. Since #2521 a follow-up nurse visit lists Medication while a supplement is due.
- Follow-up Treatment Review, Prenatal Medication tab: `.form-input.yes-no.iron-folic-acid` always, and `.mebendezole` from 24 weeks while
  Mebendazole was not given or reported at an earlier visit. A "No" there puts Mebendazole into Next Steps › Medication Distribution.
  A first visit has no Treatment Review record, so Next Steps never offers Mebendazole there. Its "Why not?" reads Out of Stock, Known Allergy,
  Patient Unable to Afford, Patient Declined, Other (the Medication activity's first reason is Lack of stock).
  The full first-visit helper chain needs EGA ≥ 28 weeks: `completeMentalHealth` waits for a card shown only then.
  Below 28 weeks, leave `completeMentalHealth` out and the rest of the chain runs (19, 20 and 25 weeks tried).
- With labs sent to the lab, Next Steps ends on Wait → Pause Encounter, which ENDS the visit (`scheduled_date.value2` = that day)
  and lands on `#pincode` drawing the main menu. A later day's results go in through Case Management › ANC Labs.
  Wait shows only once it is the last open Next Steps task, so it is missing from the tab list until Next ANC Visit is saved.
  Its form is `.ui.form.wait`: `.icon-labs` "Patient has labs pending…", `.icon-vitals` "Patient needs to return in 2 hours…". Since #2752 each shows only while that thing is awaited
  (performed minus completed tests of `prenatal_labs_results`); develop showed both for anything performed.
- One open visit gives every Wait state (20 w, full chain without Mental Health, 145/95, all labs No; ~75 s unrecorded, 150 s recorded): change a lab tab from No to performed (point of care, or Lab),
  enter its result or do the recheck through ANC Labs while the visit stays open, then reopen Next Steps. Hemoglobin 12, Malaria Negative and a 120/80 recheck bring no other task.
- BP 165/100 at 19 w 5 d gives `chronic-hypertension-immediate` + `high-risk-of-preeclampsia-initial`; at 36 w 5 d
  `gestational-hypertension-immediate`. Next Steps then has Medication Distribution, which `completeNextSteps` fills.
- Severe preeclampsia fixture: `completeExamination(page, { vitals: { sys: '165', dia: '115' } })`, then reopen Examination from Completed →
  Core Physical Exam → "Tender to Palpation right upper" (ticking it unticks Normal) → Save. At 28 w and at 37 w that visit stores
  `gestational-hypertension-immediate` until a protein result arrives (before #2511 also `high-risk-of-preeclampsia-initial`).
- High risk of preeclampsia comes from chronic hypertension only (before 20 w, at the visit, the recheck or an earlier visit) since #2511;
  gestational hypertension alone gives none. "Hypertension before pregnancy" in Medical History, twins, diabetes and previous preeclampsia still do.
  Medication Distribution's hypertension header reads "Chronic hypertension" or "Pregnancy-Induced hypertension".
- Prenatal Urine Dipstick tab: performed Yes → `immediate-result` (first label Point of Care, or Lab) → Short Dip. Point of Care
  shows three selects: protein, pH, glucose; protein and glucose share the options 0, +1 … +4. Lab Results shows the same selects.
  At 37 w+ a point-of-care result that diagnoses an emergency jumps to Next Steps behind the warning, leaving the other lab tabs unasked.
- Eclampsia fixture: Dating, History, Examination, then Danger Signs "Convulsions" (no other activity needed). After 165/115 it also gives high risk
  of preeclampsia on develop; gestational hypertension is not stored beside eclampsia. Next Steps is Referral + Next ANC Visit; Next Steps completes only once both are saved.
  Dating answered "not confident" with a reason adds an ultrasound referral to the same Referral form (nurse only).
- Moderate Preeclampsia fixture: 26 w, 165 / 100, then reopen Examination from Completed → Core Physical Exam → the first "Edema" (hands) →
  Save: `moderate-preeclampsia-initial`, Next Steps Referral + Next ANC Visit. A later visit then has Treatment Review and Medication Distribution.
- A later visit at 150 / 95 after earlier hypertension: Medication Distribution recommends Methyldopa three times a day, and Save stays off
  until that option is ticked (server `methyldopa-3`).
- The same visit with hand edema (reopen Core Physical Exam) or protein +1 or more: develop stores no Moderate Preeclampsia; PR #2535 stores
  `moderate-preeclampsia-initial` with Referral (lab protein later: `-recurrent`; at 37 w the edema save opens Next Steps behind the immediate-delivery warning).
- Moderate risk of preeclampsia from BMI: reopen Examination from Completed → Nutrition Assessment → weight 80 (height 160 from the helper) → Save.
  BMI 31 gives moderate risk on its own, also beside gestational hypertension at 28 w (since #2511), with Aspirin. Beside chronic hypertension only high risk is stored.
- "Hypertension before pregnancy": after `completeHistory`, reopen History from Completed → Medical History tab → tick it (it unticks that group's
  None of the above) → Save. `.ui.checkbox` wrappers carry no `checked` class; read `qa.state().choices`.
- Two-visit fixture: earlier visit on a page clock 14 days back, upload, `backdatePrenatalEncounter(name, 14)` to end it, sync, reload, then
  Subsequent Antenatal today. A later visit after hypertension has Treatment Review (Prenatal Medication, Hypertension Medication: still taking,
  missed doses, adverse events; adverse Yes adds a hospital-referral question). Its Medication Distribution reads "previously diagnosed with
  Hypertension … remain unchanged" and lists Carvedilol/Amlodipine steps; the report adds "(continued)".
- With Healthy Start on, End Encounter stayed disabled after the full first-visit helper chain (Ultrasound, Malaria Prevention, Photo left in To Do).
  Visits a week apart on a shifted page clock: upload, then `backdatePrenatalEncounter(name, offsetDays)` ends the latest visit on its own day. A visit with labs at the lab ends itself (Pause).
- Same-day vitals recheck: visit 145/95, Next Steps ends on Wait › Pause; then Case Management › ANC Labs › the entry › Examination
  (`completeRecurrentExamination(page, { sys, dia })`). Recheck 145/95 stores `gestational-hypertension-recheck` at 20 w+, `chronic-hypertension-recheck`
  below; Next Steps › Medication Distribution offers Methyldopa. 165/100 schedules no recheck.
- Later lab result, one test only: `completeLaboratoryNurseForLab(page, { onlyTabs: ['Random Blood Sugar'] })`, press `.icon-back`, then
  `completeLaboratoryNurse` answers the other tabs No. A non-emergency Lab Results save returns to the recurrent encounter page, not Next Steps.
- Recurrent Next Steps: the Medication Distribution tab is found by its label, not `icon-next-steps-treatment`. After its last save the page
  returns to the recurrent encounter; the report is under its Reports tab.
- Medication record: server `prenatal_medication_distribution`, `field_prescribed_medication` (`aspirin`, `none-recurrent`) and
  `field_recommended_treatment` (`methyldopa-2`). The visit and its recheck share one record.
- Vitals recheck at 38 w: visit 145/95 with protein +1 at the visit stores only `depression-not-likely`; Next Steps is Health Education, Next ANC
  Visit, Wait. ANC Labs lists "Pending Vitals Recheck"; the recurrent Examination recheck 145/95 gives `moderate-preeclampsia-recurrent-ega-37+`,
  the immediate-delivery warning and Next Steps › Referral only.
- A hospital referral in the visit's Next Steps comes without a Wait task even while labs are pending: the encounter page then shows
  PAUSE ENCOUNTER enabled, which ends the visit and keeps the ANC Labs entry.
- EGA lines are not all "≥": diabetes vs gestational diabetes splits at `egaWeeks > 20`, so 20 w 1 d is still diabetes.
  Read the comparison in `Pages/Prenatal/Activity/Utils.elm` before choosing a fixture's weeks.
- With Healthy Start on, a nurse visit has an Ultrasound activity: viable, fetuses, location, the scan
  date, and weeks + days by scan. Saving it re-dates the pregnancy from the scan. The scan date is
  `field_execution_date` on `prenatal_ultrasound`.
- Healthy Start GWG: the Nutrition Assessment form of a later visit shows "GWG Classification:
  Inadequate" when the gain since the previous weight falls short. Move the earlier visit and its
  measurements first (pitfalls, backdating).
- The verdict is `.gwg-value` (Adequate green / Inadequate red); each Nutrition save stores it on the encounter's
  `prenatal_indicators` (`adequate-gwg` / `inadequate-gwg`, server `field_prenatal_indicators`). Expected gain is
  23.5 g/day before 13 weeks, 60 g/day after (73 if underweight), from the previous nurse visit's start to this visit's start.
- With Healthy Start off the same form shows the four-level verdict and "Pre-pregnancy baseline BMI". The flag reaches the
  tablet after `syncAndWait` and a reload; the Ultrasound card then goes. A watch run's `ddev drush vset hedley_admin_feature_healthy_start_enabled 0|1` was accepted (PR #2698).
- No form takes a reported pre-pregnancy weight any more. Set it on the server as `field_weight` on the visit's `last_menstrual_period` node (wrapper save, sync); the device's LMP row then holds `weight`.
- Progress report weight gain chart (`.weight-gain-info`): table rows `th`/`td` (EGA, then "Weight gain" per nurse visit), then an `svg` with `.red-area` / `.green-area` (`.yellow-area` without
  Healthy Start) polygons, `polyline.data` and class-less `circle` points. x = 110.9 + weeks × 626.8/42, y = 506.7 − kg × 386.8/26; a gain below 0 kg is not drawn.
  Points and the booking date are the visits' start dates, so moving only the encounter's `field_scheduled_date` moves them. The plot's frame rect has no fill: any part no zone covers shows black.
  Since #2698 a Healthy Start chart draws `.blank-area` (white, grid showing) from week 0 to booking, then red and green. Women `Qa2698PrA`–`D` / `DevA`–`D` (12, 12, 16, 13 w bookings) stay on the server for re-reads.
- A nurse visit's save day can differ from its visit day without drush: shift the page clock (The QA driver), open the
  visit on one day and reopen it later. Subsequent Antenatal reopens an open nurse visit from any earlier day.
- Progress report panes: chronic hypertension and diabetes are under `.medical-diagnosis`; gestational hypertension
  ("Pregnancy-induced hypertension"), gestational diabetes and preeclampsia under `.obstetric-diagnosis`.
- Progress report header: `.header-pane .edd .value` and `.ega .value`; Patient Progress baby icon `img[src="assets/images/icon-baby-due-date.png"]`, class `rotate` = drawn head down, beside `.due-date-label`.
  Since #2740 the header EGA counts to the conclusion date of a pregnancy with an outcome, and reads "----" once the report's due date is 92+ days past; develop counts to today.
- An ended visit's progress report: Participant Directory → `span.patient-record` → `.pane.progress-reports` button
  Antenatal Care → `.entry.antenatal .icon-forward` (one row per pregnancy). It writes nothing. Opened by a CHW, the report leaves out the
  pregnancy's last encounter, so its Medication History shows only earlier nurse visits.
- Medication History pane: `.medication-history .entry.medication`, one row per supplement (name, date or "--"). Since #2549 the Mebendazole
  row also takes a Next Steps hand-over; the latest date across both wins.
- Prenatal progress report: Reports tab → Clinical Progress Report (`h.progressReport.openReport(page,
  'prenatal')`). The Obstetric History pane is the first `.risk-factors`; diagnoses are under
  OBSTETRIC DIAGNOSIS. The encounter page's red `div.alerts` icon opens `.alerts-dialog` (High Risk
  Factors, such as convulsions at a previous delivery). The icon is absent when there is no alert.
- An encounter's `field_scheduled_date` holds the start in `value` and the end in `value2` (null =
  still open); the tablet's `scheduled_date` mirrors it as `{ value, value2 }`. Editing either with drush and syncing
  moves the visit on the device. For a visit started yesterday and still open, set only `value`:
  `backdateEncounter` sets both, which ends the visit.
- Nurse postpartum hospital referral: after the postpartum helper chain, reopen Examination from Completed → GU Exam → tick "Bleeding" →
  Save: excessive bleeding brings Next Steps › Referral (hospital only). Stored as `nurse-postpartum` with `hospital, hospital-referral-form`.
- Nurse postpartum mental health referral: a woman with no visits, all postpartum helpers but Mental Health, then the EPDS by hand (~100 s recorded). No specialist: Next Steps asks
  for the hospital (since #2775; develop has no Next Steps); specialist: the specialist only. Totals: 9–11 Possible, 12–13 Fairly High, 14+ Probable, Q10 not "Never" Suicide Risk.
  Reopened in the same session, the form shows its last step, the specialist question; "< Back" rewinds to the scores, so one visit gives every total.
  Changing specialist Yes to No keeps `mhs, mhs-referral-form, mhs-accompany` stored beside the new hospital answer, at antenatal visits too.
  The progress report's "EPDS performed on <date> - <result>" line never names a referral; read `prenatal_send_to_hc` instead.
- Hospital + ultrasound referral fixture: Dating "not confident" (Irregular Menses), 26 w, `completeExamination` 165/100, then Core Physical Exam hand Edema → Mild to Moderate
  Preeclampsia; full chain without Mental Health ~60 s (210 s recorded). Next Steps: Referral (hospital, ultrasound) + Next ANC Visit, no Wait; the visit can stay open.
- Lab results Referral fixture: send Hepatitis B + Hemoglobin to the lab, enter only Hepatitis B Positive: the ANC Labs entry stays open (Hemoglobin owed), so the recurrent
  page is reachable after a reload; its Next Steps is Referral (hospital only) behind a "tested positive for Hepatitis B" popup. A record holding only the ultrasound answer
  opens that hospital question with No already chosen, no reason, 1/2 (develop and #2594); since #2619 it opens unanswered, 0/1.
  The Hepatitis B save stays on Lab Results (next tab), so press back to the recurrent page for Next Steps.
- Cheap Referral fixtures (~10 s): Dating (confident) + Danger Signs "Convulsions" opens Next Steps › Referral asking the hospital at once. Changing the dating to not
  confident from Completed then adds the ultrasound question to the same form; Laboratory can still be sent to the lab on that visit for a lab results Referral.
  After a Referral saved by hand, `completeNextSteps` saved Next ANC Visit and returned on the encounter page, with no Pause; ANC Labs lists the entry anyway.
- Prenatal Next Steps › Referral: one `.form-input.yes-no.referral` per facility, hospital first, then `hand-referral-form` (Yes) or "Why not?"
  (No; Client refused first). Its Save has neither `active` nor `disabled` when pressable. With LMP not confident, eclampsia asks hospital and ultrasound.
- A nurse postpartum visit for a woman with no visits: Examination (`completeExamination(page, { isPostpartum: true, vitals })`) runs straight
  after the start; To Do then lists Pregnancy Outcome, Symptom Review, Maternal Mental Health, Breastfeeding, Family Planning, Treatment Review.
- Postpartum Specialty Care (`.icon-task-speciality-care`) shows only when an earlier nurse visit holds diabetes or a hypertension-like diagnosis
  (NCD) or HIV (ARV). Its form reads "You were diagnosed with Diabetes during your pregnancy." with `.form-input.yes-no.ncd` (`.arv` for HIV).
  NCD No adds Next Steps › Referral "…Refer patient to NCD services…"; the report's Medical Diagnosis then reads "Diabetes - referred to NCD program
  for post-partum management on <date>". Server: `prenatal_speciality_care` `field_speciality_care_signs` (`none` = not enrolled), referral `ncd`,
  `ncd-referral-form`, `ncd-accompany`. A postpartum visit on the day after a 15 w visit is accepted; the seven activities' helpers ran in ~2 min.
- Prenatal participant page buttons: nurse — FIRST ANTENATAL ENCOUNTER / SUBSEQUENT ANTENATAL
  ENCOUNTER / POSTPARTUM / RECORD PREGNANCY OUTCOME; a CHW's first reads FIRST ANTENATAL VISIT.
  `qa.state()` marks the off ones `[disabled]`, but read straight after navigating it can show
  stale marks and list the hidden "YES / NO - DOCUMENT PREGNANCY OUTCOME" popup buttons; check the
  screenshot when it matters. Postpartum is on for a woman with no visits, so
  no backdating is needed to reach one. A CHW viewing a pregnancy with only nurse visits
  gets the `.open-pregnancy-popup` warning; its "No - document pregnancy outcome" works only once
  a visit has ended.
- A CHW's new antenatal visit for a woman a nurse has seen opens the progress report first, with no back arrow; Reviewed, at the bottom, opens the visit.
  See Lab Results there has no back arrow and no button (develop, 2026-12-30): only a reload leaves it. The participant page first asks about the open pregnancy: press Yes.
- The prenatal participant page shows no name: only "Select Antenatal Visit", the three visit buttons and Record Pregnancy Outcome.
  Each button is `div.ui.primary.button` with its text in `.button-label`; `disabled` is only a class, and the click handler stays attached, so prove
  "a tap does nothing" with `page.mouse.click` at the button's centre, not a forced click.
- Nurse buttons since #2611 (`resolveNurseVisitButtons`): an open visit enables only its own type, so an open antenatal visit keeps Postpartum off (develop: on, and its tap
  starts a second open visit). A visit started earlier and ended today leaves Postpartum on; started and ended today, all three off. An ended postpartum visit leaves only Subsequent on.
- Visit-date fixtures for this page need no activities: start the visit, leave, upload, set the newest encounter's `field_scheduled_date` (`value` only keeps it open), sync twice, reload.
  The device row is `prenatal_encounter` with `prenatal_encounter_type`, `individual_participant` and `scheduled_date`. A woman built on develop reads the same on a fresh device with the PR build,
  so one fixture serves both builds. Eight women, dates and readings took about four minutes.
  The CHW's labels read FIRST ANTENATAL VISIT / SUBSEQUENT ANTENATAL ENCOUNTER / POSTPARTUM. A CHW visit without nurse visits opens behind
  a "has not yet been seen at the health center" notice (OK).
- CHW buttons with a visit left open on an earlier day: an open postpartum visit is reopened by Postpartum on any day (since #2540), First
  and Subsequent off. An open first visit from yesterday gives Subsequent and Postpartum on; Subsequent starts a new `chw-2` visit.
- CHW visits 2 and 3: the day after a visit 1 left open, Subsequent Antenatal is offered. Visit 2
  is Danger Signs, Birth Plan, Health Education, Next Steps; visit 3 has no Birth Plan. Visit 3's
  Health Education also asks `family-planning`, which `completeHealthEducation(page, 3)` leaves
  unanswered. Without danger signs, Next Steps is the card "Appointment Confirmation" with tasks
  Appointment Confirmation, CHW Follow Up and, once the pregnancy is dated, Next ANC Visit.
- Next ANC Visit shows a date computed from the EGA at the visit's start (`.ui.form.next-visit .date`;
  EGA 20–25 weeks gives six weeks on) and saves it to the encounter's `field_next_visit_date`.
  Saving the last Next Steps task opens the progress report.
- Nurse Danger Signs "Convulsions" diagnoses Eclampsia, an emergency referral: Next Steps opens at once
  behind a warning (CONTINUE), and End Encounter then needs only Next Steps, not the other activities.
  The device row `prenatal_encounter` holds `prenatal_diagnoses: ["eclampsia"]`; the progress report
  lists it under Obstetric Diagnosis. On a re-paired tablet, FIRST ANTENATAL ENCOUNTER reopens the open visit.
- CHW Child Nutrition, 2 years, height skipped, 8 kg, MUAC 11, Edema: the Nutrition save shows the
  "Severe acute malnutrition, severely underweight with danger signs" popup and opens Next Steps. The page
  stores an assessment itself; the follow-up re-save adds `danger-signs-present` (`nutrition_nutrition` row,
  `nutrition_assesment`). Without it the stored value reads `danger-signs-not-present`.
- Pregnancy Outcome inside a postpartum visit closes the pregnancy on Save and returns to the
  still-open visit. The participant page then ignores that pregnancy (B-373).
- CHW visit 2 with no danger signs: Danger Signs, Birth Plan, Health Education, Next Steps; Next Steps
  is Appointment Confirmation, CHW Follow Up, Next ANC Visit. Next ANC Visit shows a date computed
  from the LMP; saving it as the last task opens the progress report, which carries End Encounter.
- CHW postpartum visit with a mother's danger sign: Next Steps is Send to Health Center, CHW Follow Up, Health Education. The child's danger-sign list shows after a stillbirth too.
- CHW postpartum visit: Pregnancy Outcome, Danger Signs (tick "None of these" for mother and child),
  Next Steps. Postpartum Danger Signs has two "None of these" lists, so `completeDangerSigns` fails
  there. With no danger signs Next Steps is Health Education, plus Newborn Enrolment after a
  live birth — record a stillbirth (outcome option 3) to skip it. Saving Next Steps opens the
  progress report, which carries End Encounter. Ending either role's postpartum visit lands on the
  main menu.
- Newborn Enrollment (Next Steps tab, `.form.newborn-enrolment`): "Click on 'Enroll Newborn'…" with the button `active`, or "Newborn is already enrolled" with it
  `disabled`. The button opens `#person/prenatal-next-steps-<date>-<encounter uuid>/new/<mother uuid>`; Save sends a PATCH of the pregnancy
  (`individual_participant`) and returns to Next Steps. After a reload Next Steps opens on its first tab (Health Education): open the
  Newborn Enrollment tab by its label before reading it. With every task done, Next Steps sits under the encounter's Completed tab.
- A second encounter on the same day is impossible: backdate the first with
  `h.common.backdateEncounter(name, type, days)`, then sync before starting the next.
  Well Child measurements point at their visit through `field_well_child_encounter`; set each one's
  `field_date_measured` to the same day (`node_save`), and the device shows the new dates after a sync.
- Well Child Head Circumference: its tab shows only for children under 36 months. Under the
  input, "Previous measurement: <cm>" or "No previous measurement on record". "Not taken" is
  stored as 0 cm with a `not-taken` note. A nurse's existing child is reopened through Clinical →
  Individual Encounter → Standard Pediatric Visit → search → forward icon, and a new visit
  starts with "Standard Pediatric Visit Encounter". A CHW's Well Child visit also has the tab (at 12
  months, between Height and MUAC), so pass `headCircumference` to `completeNutritionAssessment`.
- Well Child height form: the first Nutrition Assessment task. With Healthy Start on, a child under 24 months on the visit day has
  "Length" in the task, title, z-score label and out-of-range message; otherwise "Height" (#2814). Boy, 84 cm: z −1.07 at 23 months, −1.24 at 24.
- Earlier visits outside E-Heza (#2818): `.earlier-visits` under the Nutrition Assessment tasks of a nurse's Standard Pediatric Visit,
  Healthy Start on, under 24 months. An open form replaces the tasks and is still open after leaving the page: press Cancel first.
  They close no follow-up: the server closes nutrition ones on a new follow-up or Home Visit, immunization ones on a new Well Child Visit (`hedley_case_management_node_insert`).
- `.growth-charts circle.hollow-point` are those visits, `.growth-legend` the legend. Over 5 years only head circumference can show them.
- Out-of-range message: enter 1050 cm and press Save. It is a WARNING! dialog closed by CLOSE; the form keeps the value. The CHW's form also has "Unable to take measurement".
- Language: `li.item` "Kinyarwanda" / "English" in the page header, also inside a form. The out-of-range sentence is English in Kinyarwanda too. Switch back at the end.
- Head circumference for a boy aged 24 months: 38 cm is z −7.53 (microcephaly), 55 cm z 4.96
  (macrocephaly), 48 cm normal. Beyond ±3 a `div.ui.active.modal.danger-signs-popup` warns, and the
  reading saves only on its CONTINUE. The warning is kept on the visit (`field_encounter_warnings`;
  on the device the `well_child_encounter` row's `encounter_warnings`), not on the measurement.
- Newborn exam Birth History (Pregnancy Summary, `.ui.form.pregnancy-summary`, card "BIRTH HISTORY" `.icon-task-history`): its four yes/no inputs have no name class, so `qa.form()` keeps one. Read them by position:
  Apgar, birth length, complications, defects. Yes shows checkboxes (`.ui.checkbox.activity`, 7 complications, 16 defects, labels "HIV", "Maternal Hemorrhage", "ClubFoot"); `completePregnancySummary` leaves No / No at 9/9.
- Server: `well_child_pregnancy_summary` with `field_delivery_complications` / `field_birth_defects` (`none`, `hiv`, `maternal-hemmorhage`, `club-foot`). The Well Child progress report's Child Scorecard tab shows "Birth Defect: Yes/No" from it.
- Nurse ECD at 5 weeks: 2 yes/no questions; at 19 months 26, all No gives the "refer the child to a specialist" popup.
- Nurse ECD at 24 months: 31 yes/no questions. All No gives an encounter-page popup ("Child is behind
  on ECD milestones…", CONTINUE) and the warning `warning-ecd-milestone-refer-to-specialist`.
- Report Immunization History (Well Child, Child Scorecard, Patient Record): `.pane.vaccination-history .entry.vaccination` with `.cell.name` (full names,
  "Oral Polio Vaccine (OPV)"), `.cell.date p`, `.cell.next-due`, `.cell.status`. A child with any Well Child or Child Scorecard record gets one row per vaccine, MR first and BCG last;
  a vaccine with no dose has an empty date. Tabs `.ui.segment.tabs button`: Standard Pediatric Report / Child Scorecard (NCDA scorecard, immunization row V/X per month).
- Well Child progress report (`#reports-tab`): Active Diagnosis lists the visit warnings as
  `.entry.diagnosis` — "Microcephaly ONGOING 14/10/2026", "Missed ECD Milestone - 24 Mo …" — or
  "No matches found". REVIEW PRIOR DIAGNOSIS swaps in the Prior Diagnosis pane (`.pane.diagnosis button`); its back arrow
  (`.head .link-back`) returns to Active. A child's Patient Record draws the same report (`div.page-report.well-child`), on
  a full load too, so it is the way to read a child with no open visit.
  Malnutrition is Ongoing only when it is dated the day of the latest nutrition assessment. With #2809, signs without malnutrition count only when the same visit has
  weight (or its skip) and, from 6 months, MUAC; a Follow Up belongs to the day of its visit's signs. Before it (#2807), signs alone count and a Follow Up counts on its own day.
  Prior Diagnosis stays chosen after leaving the report: press its back arrow before reading Active again. `hasText: 'Prior Diagnosis'` also matches the "Review prior diagnosis" button.
  Under 6 months: height 64, weight 5.0 gives "Severely Underweight"; 65 and 7.4 is normal. Pediatric Visit asks for MUAC on the last day of a shorter month (born 31/05, on 30/11), Nutrition a day later.
- Weight can be skipped only on the Burundi site. On Rwanda set the visit's `field_skipped_forms` to `weight` on the server (`node->revision = TRUE`, `node_save`), sync, and read `skipped_forms` on the device row.
- An older Nutrition visit is not offered by the menus: keep its address (`#nutrition-encounter/<uuid>`) and open it for a Follow Up saved days later. A visit left open while the clock moves takes a next-day Follow Up directly.
- A child born on an exact date: swap `globalThis.Date` in the driver command for a class whose `new Date()` is that date, call `h.common.registerChild(… { ageMonths: 0 })`, restore it in `finally`.
  Moderate acute malnutrition at 10 months: height 72, MUAC 12, weight 8.5; normal: 73, 14, 9.2. The group report shows the same panes.
  The WhatsApp dialog names the Active Diagnosis section "Acute Illness History".
- A nurse visit where only head circumference is saved can be left open; a later day's "Standard Pediatric Visit Encounter" starts
  a new visit. To put an earlier visit in the past, set the visit's `field_scheduled_date` value and value2 and each measurement's
  `field_date_measured` (`field_well_child_encounter`) by drush, after upload; `drush eval "eval(base64_decode('…'));"` keeps the php quoting simple.
- Well Child progress report growth charts (`.growth-charts svg`, title `text.gender`): under 26 months Length-for-age,
  Weight-for-age, Weight-for-length 0–2 and head circumference (0–13 weeks below 13 weeks); under 60 months the 0–5
  set; older, Height-for-age 5–19, Weight-for-age 5–10, HC 0–5. Read geometry from the SVG: labelled lines `line.st18`,
  inner `line.st19`, left labels `text.st16` at x 95.4252/88.4252 (y = transform y − 2), the child's dots are circles
  filled `#06B9FF`; the plot runs y 506.7 (minY) to 119.9 (maxY) in `ZScore/View.elm`'s configs.
- The first `svg` in `.growth-charts` is the 0×0 markers element (`viewMarkers`): waiting for it to be visible times out. Wait for
  `.growth-charts svg line.st18` attached, and count charts from index 1. Gridlines and labels come from the config alone, not the child's data.
  `text.st16` also holds the x-axis month numbers: take y-axis labels by x (95.4252, 88.4252 or 745.0155 on the right).
- Chart SVG for geometry checks: the child's dots are `circle` without a class (`circle.z-score-white` are label
  backgrounds), joined by `polyline.child-data`; reference curves are `polyline.*-line-new` in the order −3, −2, (−1), 0,
  (+1), +2, +3; x-axis `line.unit-line` (labels `text.st20`) and `line.unit-breakdown-line` (labels at y 516.5436);
  z-score labels are `text.st23`. The plot runs x 110.9 to 715.4. Since #2648 a measurement at an age outside an age chart's range is not drawn
  (before, it sat on the nearest edge); a value beyond the scale, or a length beyond a weight-for-length chart, is still drawn on the edge.
  The 0–5 age charts run to day 1826 since then: points sit up to 0.33 px left of the older build's and each curve holds 1827 points.
- Age-chart fixtures: register with the exact birth date by hand (`h.common.setDate` on `.date-input`); the helpers take
  whole months only. WHO −2 SD values come from `client/src/assets/z-score/*anthro.txt` (M·(1+L·S·z)^(1/L)).
  `registerChild(… { ageMonths })` keeps today's day of the month, so 60, 72 or 120 months is a birthday; it stops on the participant page.
- Over-5 charts plot by whole months (`diffMonths`). Year labels are `text.st20` at the line's x − 2 (− 5 from "10"); month labels sit at y 516.5436, x − 2.
  Since #2637 they start at 60 months with the 0-5 table's day-1826 row, and a birthday dot is on its year line (weight "6" at 231.8; develop: dot 223.6, line 231.73).
  The first month of the upper weight curves then makes a small hook (boys +3: 27.86 kg, then 27.77 kg): WHO's two tables do not meet at 5 years.
- A child with a history of visits (about 30 s a visit, unrecorded): register on the real date, then for each visit set `localStorage.qaDateOffset`
  (the every-call clock, The QA driver), wait 12 s, reach the participant page from the menu and run `completeNutritionAssessment`. No reload is needed:
  `location.hash = ''` returns to the main menu. The measurements carry the shifted dates on the server. A shifted date also shows an over-five
  child the 0–5 charts (page date before the 5th birthday). Seven such children with 26 visits took about 15 minutes.
- A Patient Record draws its charts before the child's measurements load; the dots come seconds later. One fixture per chart set, read on develop and then on
  a fresh device with the PR build, lets whole `svg.outerHTML` strings be compared (seven children, both builds, about 15 minutes).
- Well Child Next Visit shows the earlier of the ECD date and the medication date. From 6 months Vitamin A puts the medication date six months on, so the ECD date shows only where it comes first (the 15-month rung).
- The ECD date follows the answers only at 5 weeks, 13 weeks and after 4 years: born 38 days ago, all Yes gives birth + 14 weeks, one No birth + 6 weeks.
  A medication answer alone never moves the date (given or not, today + 6 months). It moves only when another medicine was given at an earlier visit under 6 months ago:
  then "not given" makes that dose + 6 months the date. Fixture: 19 months, earlier visit 122 days back (page clock) with Vitamin A given and Mebendazole No.
- Next Visit form: `.ui.form.next-visit .date` (immunisation, then pediatric). Report pane `.pane.next-appointment .entry.next-appointment`. Server `well_child_next_visit`:
  `field_pediatric_visit_date`, `field_immunisation_date`, `field_asap_immunisation_date`; each save is a row in `field_revision_field_pediatric_visit_date`.
- Well Child Medication tabs: Mebendazole `icon-mebendezole`, Vitamin A `icon-treatment-review`, Albendazole `icon-albendazole`; No reveals Out of Stock first. Rwanda: Albendazole 6–12 years only.
- Immunisation correction at 5 weeks: OPV "will receive today?" No needs a reason (Out of Stock first); it moves the next immunisation date from today + 28 days to the 6-week date. Saving returns to the Overview tab.
- An earlier Well Child visit left open on a shifted page clock does not block today's: Standard Pediatric Visit Encounter starts a new visit, and after a reload reopens today's open one.
- `completeDangerSigns`'s default respiratory rate (20) brings the "signs of acute illness" warning for a 5-week and a 19-month child; the helper presses Cancel.
- `h.wellChild.createChildAndStartWellChildEncounter` always starts the visit; `h.common.registerChild(page, 'Well Child Visit', 'well-child', …)` stops on the participant page. To stop on the
  participant page, register by its steps up to `div.page-participant.individual.well-child`.
- On the device, IndexedDB `sync` → `shards` holds each measurement with `type`, `person` (uuid),
  `date_measured`, `uuid`, `vid` and its own fields under the server names (`test_execution_note`,
  `test_prerequisites`, `sugar_count`) — no `nid`: the way to confirm what the tablet itself has.
- Server fields of a lab test: `field_test_execution_note`, `field_test_prerequisites` (multi-value),
  `field_sugar_count`. A drush edit through `entity_metadata_wrapper(...)->save()` reaches the
  tablet on the next sync.
- **Home Visit › Feeding** (CHW): the nutrition participant page's HOME VISIT button starts the visit, or reopens today's open one. Receive Yes reveals the type checkboxes
  (`.ui.checkbox.activity label`); RUTF adds a sachets select (class `form-input select`, values 0–9.5; `.ui.form select` matches nothing here) and, since #2539,
  `.form-input.yes-no.eaten-with-water`. Tasks: RUTF 11, other supplement 9, receive No 5. The Well Child CHW visit has the same form as the Home Visit activity's
  Feeding tab; its Save moves to Caring. Server: `nutrition_feeding` / `well_child_feeding`, `field_nutrition_feeding_signs` (multi), `field_supplement_type`, `field_sachets_per_day`.
- **Immunisation forms** (Well Child Immunisations, Child Scorecard Vaccination History) have one
  tab per vaccine. The tab list hides a vaccine until its next dose is due, judged from the latest
  dose by number. "Received prior to today? Yes" opens Select Date: a picker whose year and month
  lists hold only the allowed range, from one interval after the latest dose to yesterday. Days
  outside it are `td.date-selector--disabled`. Each saved date returns to the form, which asks
  again while another dose is due. Answer No to stop. A CHW Well Child visit asks only about earlier
  doses; the nurse's also asks about today. OPV dose 1 less than 14 days after birth (day 13) makes OPV four doses;
  day 14 or later gives three.
  Since #2741 a birth dose from an earlier visit, in either program, keeps four doses once the form is edited (a date saved, a Delete, or "today?" Yes/No).
  Develop then expected three: after doses 2 and 3 it asked nothing more, and a "today? No" on dose 4 emptied the form, 0/0, Save on.
- Birth dose at an earlier visit, no drush (~25 s, ~85 s with Child Scorecard's NCDA): register aged 4 months, `qaDateOffset` −1 day, open only the OPV tab, enter dose 1, save; offset back to 0.
  A second-day Child Scorecard visit's `completeNCDA` waits for the Antenatal step, asked only while the child has no NCDA: mark the earlier `child_scoreboard_ncda` `field_deleted` 1 and sync.
- OPV records on the server: `well_child_opv_immunisation` and `child_scoreboard_opv_iz`, with `field_administered_doses` (`dose-1` …), `field_administration_dates`
  and `field_administration_note` (`administered-today`, `administered-previously`, `lack-of-stock`); a declined dose with no earlier one saved stores no doses.
- Immunisation form controls: tab `#tasks-bar .link-section:has(.icon-<bcg|opv|dtp|pcv13|rotarix|tetanus>-vaccine)`;
  form `.ui.form.vaccination`; history rows `.history-entry` (`.dose`, `.date`, `.delete` only on this visit's latest
  dose). The date field `.form-input.date` opens the calendar; its SAVE, then `.update.actions` Save, record the dose.
  "Will receive today? Yes" hides the "prior to today?" question. A tab with nothing left to ask reads "0/0 Tasks
  Completed" with Save on, also while the next dose is not yet due: to show "no more doses", date the last one over 4 weeks back. Prenatal Tetanus dose 1's range starts at the mother's birth date: pick the year and month first.
- A child exactly 70 days old (born 10 weeks ago) gets DTP, PCV 13 and Rotarix dose 2 due today once dose 1 is dated
  on day 42; a CHW sees a Well Child Visit at that age (not the newborn exam). `completeNCDA` works for such a
  Child Scorecard child, which is then offered Vaccination History alone.
- **A child followed by both Well Child and Child Scorecard**: the CHW registers the child under
  Child Scorecard, at Akanduga, and the nurse finds the child at Nyange. A nurse's Standard Pediatric
  Visit creates the Well Child participant. Both forms read one combined history of the two
  programs. Its order on develop depended on which program held which dose, so try both arrangements.
- **Duplicate participants** (two `individual_participant` nodes, one person, one type) are built on the
  server: a node with `field_person`, `field_encounter_type`, `field_expected` (start date), `field_uuid`
  and `field_deleted` 0; shards fill in on save. An encounter moves by `field_individual_participant`.
- Develop's participant pages pick the participant with the LOWEST uuid (Dexie order), so a chosen uuid
  (`00000000-…` or `ffffffff-…`) decides develop's pick. Since #2455 new encounters go on the earliest start date.
- An encounter, participant or measurement (`prenatal_mebendazole` tried) with `field_deleted` 1 drops out of the tablet's queries after a sync: the way
  to hide a stray record from a fixture, and to bring it back. A hidden earlier Mebendazole makes a later visit offer it again.
- From the main menu, an in-app jump to `#well-child-encounter/<uuid>` (location.hash) showed a spinner for a
  minute. Reach the visit through its participant page.
- Child Scorecard offers Vaccination History only after NCDA is saved
  (`h.childScoreboard.completeNCDA`), and only while the history shows the child behind. End Encounter stays disabled until it is done; the NCDA is stored either way.
- Saving Vaccination History's last tab opens the progress report. An earlier dose is entered with Yes, `h.common.setDate(page, date, '.ui.form.vaccination .form-input.date')`,
  then `.update.actions` Save; the tab then asks about the next dose. The participant page's Child Scorecard Encounter reopens today's open visit (wait ~5 s first).
- **NCDA Antenatal Care step with recorded visits** needs a child linked to a pregnancy (`field_newborn`) that has prenatal
  encounters. CHW at Akanduga: register the mother, First Antenatal Visit with Pregnancy Dating only, leave; sync, set the
  encounter's `field_scheduled_date` value and value2 to a past day (ends it), sync, reload; Subsequent Antenatal is offered
  again, twice; then Postpartum → `completeChwPostpartumVisit` enrols the newborn. About 1 minute in all.
- The step shows the visits' start dates and, on Yes to "not recorded above", a 9-month grid (`.form-input.anc-months .item`:
  `.month-number`, `input` classes `checked`/`disabled`, tap target `.month-radio label`). Month = `Date.diff Months` from LMP
  (EDD − 280 days, or birth − 280 days without a pregnancy) + 1; a picked month stores LMP + N−1 months + 14 days. The counseling
  message is `.label.counseling`, shown while recorded visits + picked months < 4.
- The step is asked only while the child has no NCDA from any host (Child Scorecard, Nutrition, Well Child, group). Marking
  the saved NCDA node `field_deleted` 1 and syncing asks it again, so one fixture child serves several hosts.
- Nutrition NCDA (nurse at the health centre) opens behind a "proceed?" modal and has no Nutrition Assessment step.
- NCDA at the health centre (Nutrition, Well Child, group) does not ask FBF or "is Ongera being consumed"; Child Scorecard asks all five
  Yes/No pairs. A follow-up shows only under main Yes. Server nodes `child_scoreboard_ncda`, `nutrition_ncda`, `well_child_ncda`, `group_ncda`, field `field_ncda_signs`.
- Group NCDA has no step tray: Save moves step by step and the last step saves. Reopen it from the child's Completed tab, where it stays on screen after saving.
- Head circumference is stored in `well_child_head_circumference`: `field_head_circumference` (0 when not taken) and `field_measurement_notes` (`not-taken` / `none`).
- An activity with several tabs stays under To Do until every tab is saved.
- Well Child Nutrition Assessment: Height / MUAC / Nutrition / Weight tabs, each with its own
  Save; the Rwanda ranges are printed above the inputs (height 25–250 cm, MUAC 5–99 cm,
  weight 0.5–200 kg).
- ANC Examination: Vitals / Nutrition Assessment / Core Physical Exam / Obstetrical Exam /
  Breast Exam. Height, weight, BMI and MUAC share one task and one Save; fundal height is on
  Obstetrical Exam behind "Is fundal palpable? → Yes". Neither form prints its ranges.
- **A group session's Participants page lists only mothers checked in today**, so a new day's session looks
  empty; Attendance's "Display all mothers / caregivers" lists every member from earlier runs (Nyange I has dozens).
  Build families: Attendance → Add New Participant → register the mother → her person page → Add Child →
  "is the parent of" → Save (checks her in). The child's activities are then under PARTICIPANTS in the header →
  the mother's card → the baby icon. Programs at Nyange: PMTCT, FBF, ACHI; FBF has only Nyange I.
  Groups by nid: Nyange I 92 `fbf`, Nyagne II 93 `pmtct`, Nyagne III 94 `achi`; the program buttons read FBF, PMTCT, ACHI. No local Sorwathe group.
- Participants cards cut names to "E2ETest Qa2532…", so a video shows counts, not names; Attendance shows full names.
  The Activities page cards read "<n> / <N> Completed" per activity and settle about a second after the page opens.
- From a session page, `.link-back` three times reaches the main menu in-app (Participants → Groups → Programs → `#pincode`).
- **The five-minute forget**: data a page asked for is dropped five minutes after no page asks for it (`CheckDataWanted`,
  `App/Update.elm`). Reloads are `/sw/nodes/person/<uuid>`, `child-measurements/<uuid>`, `relationship?person=<uuid>`;
  `page.context().on('request')` shows which person's data a step reloads.
- Child's Photo in a group session: mother's page → `ul.links-body li:has(.icon-baby)` → `h.groupSession.openActivity(page, 'Photo')`; Save is
  `#save-form`. The bulk Photo page is the Activities page's `.icon-task-photo`, which moves to the Completed tab once every checked-in child has a photo.
- Individual visit photo: `h.common.openActivity(page, '<nutrition|well-child>', 'photo')`; Family Nutrition (CHW): `.link-section:has(.icon-activity-task.icon-photo)`
  after `selectFamilyMember(page, 1)` picks the child.
- Group activity page (activities icon in the header → a card's `.icon-task-<name>`; Child Scorecard is
  `icon-task-history`, nurse only, and first asks "YES, PROCEED / NO, SKIP" on the activities page). Children are
  `.participant.card` (the shown one `.active`), in uuid order, not registration order; tabs are `.ui.tabular.menu .item`.
  The activities page keeps its tab, and an activity everyone finished moves to its Completed tab.
- Weight's form prints "Previous measurement: <kg>" from the child's individual history: the visible sign the child's
  data is loaded. On develop, a tap, filter or tab switch loads one level only, so it shows only for the default child.
- A group Nutrition save that assesses opens Next Steps behind a `.diagnosis-popup` (CONTINUE). From the Activities page that page has no back link:
  each task saves with `div.actions.next-steps button`, and the last returns to the activity page. On a child's own page the same tasks are
  tabs on that page (Contributing Factors, Health Education, Send to Health Center, Follow Up), each saving with `#save-form`.
  The Activities-page Next Steps (`#session/<id>/next-steps/<child>/<activity>`) opens on Contributing Factors: tabs `.link-section`, counter `.tasks-count`,
  Save `div.actions.next-steps button` (class `disabled` while unanswered; since #2696 the shared Save, `active` and dark blue when on); each save moves to the next unfinished task. Fixture (~25 s): child page MUAC 11 + Edema,
  then the Activities page's Weight 9 → "Severe acute malnutrition / With Danger Signs" popup → CONTINUE. Device and server types: `group_send_to_hc`, `group_health_education`, `contributing_factors`, `follow_up`.
  The assessment is kept on the `follow_up` node; the `nutrition` node's own `field_nutrition_assesment` stays empty when the Nutrition
  save completes the set for a child whose history was already loaded.
- Nutrition assessment copies: `nutrition_nutrition` / `nutrition_follow_up` (individual), `nutrition` / `follow_up` (group), `well_child_nutrition` / `well_child_follow_up`;
  device rows hold `nutrition_assesment` and `nutrition_signs`, the server `field_nutrition_assesment`. To make the signs copy go stale on a build without #2675: save signs Edema
  before a normal Weight (2-year-old: 87 cm, MUAC 14.5, 12.2 kg; 1-year-old: 75 cm, MUAC 14, 9.6 kg). Weight 7.5 kg at 2 years gives "Severely underweight".
- Assessment that changes after the follow-up is saved (2-year-old 7.5 kg, or group 1-year-old 6.0 kg, signs none, Next Steps done): a weight edit to normal saves the signs record and the
  follow-up once each, both `none`, and the Next Steps tasks leave the page. A signs edit to Edema saves the signs record twice and the follow-up once, on develop too.
  A group child's saved activity is reopened from the child's page `Completed (n)` tab (`.ui.tabular.menu .item`), then its icon in `.ui.task.segment`.
- Group mandatory measurements are MUAC, Nutrition and Weight, not Height. A Well Child visit shows its assessment warning when the NEXT STEPS card is opened, not after the Weight save.
- The Height activity page lists children by full name in `.participant.card`; its Save is `#save-form`.
- A mother's FBF Mother tab shows only after Lactation is answered Yes. Tabs reachable: Family Planning, Lactation, then FBF Mother.
- A child's group Progress Report: the child's page → `Progress Report` tab → `a:has(.icon-progress-report)`. Attendance lists mothers only after "Display all mothers / caregivers" or a filter. That control is a link, not a button; for a known mother, type in the filter field.
- `ul.links-head` (attendance, participants, activities icons) is on the Attendance, Participants and Activities pages only, not on a child's or mother's page: press `.link-back` first.
- Attendance row: `.item` with the mother's name; `.icon-checked-in` (checked in, tap to check out) or `.link-check-in` (not checked in). The mother leaves Participants when checked out.
- Fail one device read in the page: an init script that wraps `XMLHttpRequest.prototype.addEventListener` and, for a matching URL
  (`/sw/nodes/session?clinic=`), calls the request's `error` listeners in place of its `load` one, gated by a localStorage counter.
- Hold or fail a group save without the server: wrap `XMLHttpRequest.prototype.send` in the page for POST/PATCH `/sw/nodes/<type>` (those go through the service worker, so `page.route` misses them); `client/e2e/group-session-save-button.spec.ts` has `installSaveControls`.
- Registering a mother and child for a group session (`createMotherOnAttendancePage` + `addChildToMother`) takes about 15 s and reloads the page.
- The child-data load for one child requests `/sw/nodes/pregnancy-by-newborn/<child uuid>` (`context.on('request')` sees it).
- CHW TB visit with a follow-up: `startTBEncounter`, `completeDiagnostics` `positive-pulmonary`, `completeMedication`, `completeNextSteps`, `closeReport` if open, `endTBEncounter`.
  About 40 s, ending on the main menu. HIV is the same chain with `positive-reported`. Both start from the participant page.
- A TB first visit's Medication activity ends with a Treatment Review tab (`.icon-treatment-review`), so no follow-up visit is needed to reach it. The participant page's
  Tuberculosis Encounter button reopens the open visit.

- **HIV and Tuberculosis visits** (CHW): `h.hiv` and `h.tuberculosis` reach them. A first visit has Diagnostics and Medication; a follow-up has Medication and Symptom Review.
  Next Steps appears once those are saved. A Tuberculosis visit then opens the progress report; HIV has none.
- Prescribed Medication asks "What are the medications being taken?" at a first visit. A follow-up asks "Is the patient still taking the medications listed above?" (`medications-changed`); No opens the list.
- "Not diagnosed": HIV needs both questions answered No, Tuberculosis one. Continue in the dialog closes the record: outcome `hiv-not-dignosed` or `not-dignosed` (spelled so).
- HIV Diagnostics controls: `result-positive`, `run-hiv-test`, then a `select` with the result; the date is `.form-input.date`, Estimated `input.checkbox`. With a positive antenatal or NCD test it asks only `result-date-correct`, and No opens the date.
- A CHW-registered woman of Akanduga gets that test from the nurse at Nyange: HIV tab of either Laboratory, saved alone, visit left open. The HIV visit shows it at once on the same tablet.
- After "not diagnosed" Continue, no in-app way leads back to that visit: the HIV Encounter button starts a new record. Only browser Back reopens it.
- **An empty same-day duplicate visit**: clone the encounter node with a new `field_uuid` by drush after the first one has uploaded, then sync. The participant page keeps opening the same one of the two.

## Patient Record

- Opened from Participant Directory: search, then the row's `span.patient-record` icon (beside
  the forward arrow). An adult's record opens on the Acute Illness pane (`.pane.acute-illness`):
  one `.entry` per illness with a diagnosis — "<diagnosis> / ONGOING|RESOLVED / DD/MM/YYYY" — or
  "No matches found". An illness without a diagnosis is not listed. An entry's forward icon opens the progress report of the illness's
  latest encounter, never an earlier one.
- A child's record has a Child Scorecard tab: `.table-row` rows with `.activity` and `.months` groups (pregnancy 1-9 | 0-5 | 6-24); cells are `span.green` v or `span.red` x.
- A child's record opens the Standard Pediatric Report; its Active Diagnosis lists the illness as `.entry.diagnosis` ("Simple Cold and CoughOngoing15/12/2026"), whose `.icon-forward` opens the same report.
- Acute Illness report Physical Exam pane: `.pane.physical-exam` table, `th` classes `date`, `body-temperature`, `respiratory-rate`, `muac`; marks are `span.alert red|orange`; a "Not taken" cell has no class.
  Since #2714 each row is judged by the age at its visit, and the MUAC column shows while any visit was under 5 (an older visit's cell empty). Develop judged every row by today's age.
- An adult's filters are `div.ui.segment.filters button`: Acute Illness / Antenatal Care / Family Planning (women only) / Group Education / Demographics. The selected pane is the second `.pane` on the page.
- Family Planning pane (`.pane.family-planning`): `.entry.family-planning` rows with `.date` and `.signs` (methods joined in the record's own order, not tap order), newest first.
  Sources: group session mother Family Planning, antenatal (first nurse or postpartum visit) and, since #2729, NCD visits (asked of women aged 13–49). Develop leaves NCD out.
- Opening an adult's record after a reload asks the device for `individual_participant`, `mother-measurements`, `education_session`, `relationship`, `person`, and prenatal encounters and measurements;
  since #2729 also `ncd_encounter` once and `ncd-measurements` per NCD visit. A demo woman without visits: 7 requests.
- Antenatal pane (`.pane.antenatal .entry.antenatal`) reads "<pregnancy start> OPEN|CONCLUDED <conclusion or --/--/---->". Start and status come from the pregnancy's STORED due date
  (`isPregnancyActive`), not the report's LMP. An ended-pregnancy fixture: visit on a page clock N days back (Dating, exam), `backdatePrenatalEncounter(name, N)`, sync, clock later, Record Pregnancy Outcome
  with `h.common.setDate(page, date, '.form-input.date')` (the picker reaches 3 months back; the LMP picker 12 months) — the helper only concludes today.
- Visits on several days for one woman, no backdating: the every-call `qaDateOffset` clock (The QA driver); an NCD or antenatal visit left open on an earlier tablet day does not block a new one, and each record carries its tablet day.

## Case Management

- Nurse panes: All / Contact Tracing / ANC Labs / NCD Labs; the forward icon on an ANC Labs entry
  opens the recurrent encounter page, whose Lab Results card is `div.card div.image` holding
  `.icon-task-laboratory`. The lab technician sees ANC Labs only,
  one row per order (`<person> | ORDERED | ANC Lab Results | →`), opening
  `#prenatal-recurrent-activity/<uuid>/laboratory`: Partner HIV / HIV / Syphilis - RPR /
  Hepatitis B / Malaria / Blood Group / Urine Dipstick / Hemoglobin / Random Blood Sugar.
- Pane filter buttons are `div.ui.segment.filters button`; an entry's tap target is
  `div.icon-forward`. Entries are `.follow-up-entry`; the list does not move with the mouse wheel, so use `scrollIntoViewIfNeeded()`.
- **Both child follow-ups open, with a nurse visit already started**: start the nurse's Standard Pediatric Visit first, then a CHW Well Child Visit the same day with Edema, no vaccines, follow-up 3 Days.
  Home Visit lists "Malnutrition Signs: Edema", Immunization "Check for Immunization". The order matters: a Well Child Visit started later closes the immunization one.
- CHW panes and the Dashboard's Case Management cards and Malaria "Currently in Care" name each patient from loaded person data. A
  patient's own page is reached from the Participant Directory (`#person/<uuid>/directory`); leaving it starts that record's five-minute release.
- **Nurse after the lab technician**: once every ordered test is answered, the nurse's ANC Labs entry opens a
  "LAB RESULTS" page (`div.page-report.clinical`: patient info, a results table, REVIEW & ACCEPT), not the diagnoses
  (`openLabsResultsReviewFromCaseManagement`). "Review & Accept" opens the recurrent encounter; its Reports tab has the diagnoses.
  The entry stays listed as reviewed and then opens the encounter directly; Lab Results sits under Completed.
  With only the Urine Dipstick ordered and an emergency diagnosis (severe preeclampsia at 37 w), the nurse's entry opened Lab
  Results' Next Steps directly, behind the warning, with no LAB RESULTS review page.
  Fixture (~22 s unrecorded, 60 s recorded): no Pregnancy Dating needed; send Hepatitis B, Urine Dipstick and Hemoglobin to the lab, then enter all three as the lab technician.
  The Submit button need not be pressed. Setting `field_review_state` of `prenatal_labs_results` to `completed` or `requested` with drush, then a sync, closes or reopens the review.
- Lab technician and nurse share one tablet: `qa.signIn('3333', 'Nyange')`, then `qa.signIn('1234', 'Nyange')`.
- The lab technician's "Will this test be performed today?" No offers Lack of Reagents, Lack of Other Supplies,
  Broken Equipment, No Equipment, Not Indicated, and for Partner HIV also Not Present. Any lab technician save on
  HIV, Syphilis or Partner HIV, a decline included, lists that test in `field_tests_with_follow_up`.
- Read-only labels (`viewLabel`) end in a colon: "Will this test be performed today:", "Why not:". The question
  above a yes/no input ends in "?".
- **ANC Labs** (nurse) lists an encounter while today is before its `prenatal_labs_results` resolution
  date, labelled "ANC Lab Results", or "Vitals Recheck" while the recheck is owed. On develop, Vitals with systolic
  140–159 or diastolic 90–109 schedules the recheck only at the first nurse contact, a postpartum one included (145/95 does it);
  PR #2527 moves this to any antenatal nurse visit without earlier hypertension or Moderate Preeclampsia, never postpartum.
- On the device, `shards` rows `prenatal_labs_results` / `ncd_labs_results` carry `performed_tests`,
  `completed_tests` and `date_concluded`; the server fields are `field_performed_tests` and
  `field_date_concluded`.
- Record Acute Illness Outcome: Existing Acute Illness → Record Acute Illness Outcome → the illness's button (its diagnosis) → outcome `select` → Save.
  The outcome page is `.page-outcome.acute-illness` (`select`, first label Illness Resolved); Save lands on the main menu. The upload makes the server resolve the illness's
  follow-ups. With PR #2602 the device also stores the concluded date, so the Acute Illness pane drops the illness at once; develop keeps it until that resolution downloads.
  Clearing the follow-up's `field_date_concluded` on the server after a develop outcome gives an "illness closed by an older version" with an open follow-up.
- TB and HIV Diagnostics "not diagnosed" close the illness: end date, `field_date_concluded` and outcome `not-dignosed` / `hiv-not-dignosed` (spelled so), then the main menu.
- Withdrawing a test: reopen Laboratory, its tab, "performed today?" No, tick a `.why-not` reason,
  Save. `completeLaboratoryNurseForLab(page, { onlyTabs: ['HIV', 'Syphilis - RPR'] })` orders
  only those tabs, by their label text, and leaves the rest unanswered on the activity. To finish the visit,
  answer each other tab "performed today?" No with the first reason; Malaria's No adds one more yes/no.
- At the recurrent phase an HIV result brings Next Steps (HIV health education), so the phase ends on that save.
  Negative Syphilis or Hepatitis B, or Hemoglobin 12, bring none: the last result's save ends the phase and opens
  the progress report, which carries End Encounter.
- Recurrent Examination (the vitals recheck) is offered on develop whenever the visit's BP was marginal, on any later
  day, and after earlier Moderate Preeclampsia even when no recheck was scheduled. On a later day the last lab result alone
  still closes the entry. PR #2527 offers it only on the day the recheck was scheduled, as issue #2526 now asks.
- A labs entry saved again on a later day (a lab result entered) drops `vitals-recheck` from its stored performed tests, on
  develop and the PR alike. With nothing else owed it is concluded that day and leaves ANC Labs; the stale recheck never returns.
- The prenatal recurrent encounter page draws `.wrap-cards` too: test for the main menu with `.icon-task-clinical`.
- Encounter page cards: the label is plain text in `.card` (`page.locator('.card').allTextContents()`), counted in the "To Do (n)" tab.
- After entering results, the lab technician lands on the progress report (SUBMIT RESULTS / EDIT RESULTS); Submit
  returns to Case Management. The nurse's Review & Accept saves the tablet's whole copy, changing only the review state;
  the concluded date stays, so the entry stays listed as REVIEWED until the nurse's own last save closes it.
- A lab technician who enters only some ordered tests gets no Submit, stays on the Lab Results page, and the entry keeps no review state ("Pending").
- Every save of a labs entry sets its `date_measured` to the save day.
- A nurse's save of any prenatal lab test, a re-save of a visit's Laboratory tab included, sets the entry `review_state: completed` and `date_concluded` to today once every performed test is complete.
  On develop it does so even while a lab technician's follow-up question is unanswered, so the entry leaves ANC Labs and Follow Ups can no longer be reached.
  PR #2559 keeps it open then (`requested`, READY FOR REVIEW) until the follow-up is answered; this covers Syphilis symptoms too.
- The lab technician can enter results while the nurse's visit is still open; the nurse's entry then reads READY FOR REVIEW. A Positive partner or HIV result stores `hiv_signs: [pending-input]`,
  a Positive Syphilis `illness_symptoms: [pending-input]` (the visit's unchanged Syphilis re-save keeps it, on develop too).
- Lab Results Follow Ups questions: partner `partner-taking-arv`; the woman's own Positive HIV `hiv-program` ("Does the health center have an ARV services program?");
  Syphilis a symptoms checkbox list with "None of these". Save stays off until answered.
- Each save of a labs entry is a server revision: read `field_revision_field_completed_tests`,
  `field_revision_field_review_state` and `field_revision_field_date_concluded` by `revision_id` from `node_revision`.
- **NCD Labs** lists an encounter while today is before its results record's resolution date
  (`ncd_labs_results`: `field_performed_tests`, `field_date_concluded`). Sending a test to
  the lab sets it 35 days out. The entry opens the recurrent encounter; its Lab Results card is
  `.icon-task-laboratory`, one tab per test still owed. When nothing is left, the page reads
  "To Do (0)" — it draws no `.card` elements to count.
- Listing rows are `.follow-up-entry .name` under the NCD Labs filter. An entry edited on the server
  (performed, completed, `field_date_concluded`) reaches the tablet's `shards` row within seconds
  at syncSpeed idle 5 s; a concluded date 35 days out lists a closed entry again.
- **CHW panes list residents of the chosen village only**, by its roster (people whose five address fields match). Switching village
  with `qa.signIn` keeps the in-memory data, so the previous village's people stay loaded: the way to have a non-resident "loaded on the device".
- The roster is one in-memory list (`GET /sw/nodes/person?geo_fields=…`), asked for by Case Management, the Dashboard, village Stock Management and the
  Education Session, and dropped by the five-minute forget or a reload. Registration helpers and `qa.signIn` (to the nurse and back) keep it; `page.goto('/')` does not.
  Since #2630 a person saved or downloaded updates it at once; before, it stayed as loaded. An entry's name is `.follow-up-entry .name`.
- **Suspected Tuberculosis in the CHW Tuberculosis pane**: an Acute Illness follow-up saved with the diagnosis Tuberculosis Suspect is listed there, not under Acute Illness.
  Its entry asks "Do you want to start a Tuberculosis Management encounter for <name>?"; YES opens the Tuberculosis encounter, and the server closes the follow-up at the next sync.
- **Suspecting Tuberculosis**: Symptom Review with Cough over 14 days, then Physical Exam. The Acute Findings save opens Next Steps behind the assessment popup; Prior Treatment is never needed.
  The nurse gets Follow Up only; the CHW gets Send to Health Center and Follow Up.
- **A later visit at an illness already suspected of Tuberculosis**: the participant page does not offer that illness. Two routes reach one.
  Either a CHW tablet that has not downloaded the nurse's suspicion records it (two tablets), or the CHW saves Next Steps of a visit left open earlier that day.
- CHW Tuberculosis and HIV panes: a TB or HIV encounter's Next Steps Follow Up makes the entry ("Tuberculosis Follow up" / "HIV Follow up").
  A positive `ncd_hiv_test` or `prenatal_hiv_test` makes an HIV entry too, unless the person has an HIV follow-up (the service worker adds it, `src/js/nodes.js`).
- **A patient leaves every CHW Case Management pane five minutes after their own page was last open** (participant page, encounter, report), while the follow-up stays open. Reopening the page or a reload
  brings them back (develop and PR #2724, 2026-12-18): forgetting `FetchPerson` removes the person from `db.people`, and `fillPersonName` drops entries without one. Read a pane within five minutes, or reopen the page first.
- Case Management's loads list uuids in the path (`/sw/nodes/tuberculosis_encounter/<uuid>,<uuid>`); `context.on('request')` shows whose data a page asks for.
- **Each pane decides for itself whether an encounter clears its entry** — read its
  `generate<Type>FollowUpEntryData` and the `limitDate` its view passes
  (`Pages/GlobalCaseManagement/View.elm`) before choosing a pane for a scenario:

  | pane | `limitDate` | a same-day encounter clears the entry? |
  |---|---|---|
  | Child Nutrition (Home Visit) | `currentDate + 1` | **yes**, at once |
  | Acute Illness | `currentDate + 1` | no; the follow-up must belong to the illness's LAST encounter, with a diagnosis |
  | Immunization (Well Child) | `currentDate + 1` | **no** — only a Well Child encounter started after the entry's date clears it, so the visit that scheduled it does not |
  | Prenatal | `currentDate + 1` | as Acute Illness |

  In practice the Immunization entry is visible only on the day its Well Child encounter
  happened, which is also the day a same-day guard matters.

- Encounters that produce an entry:
  - **Child Nutrition (CHW) → Home Visit pane.** MUAC 11 (red), Nutrition "None of these",
    Weight, Height; Next Steps appears once all four are saved. Saving Follow Up ("1 Day")
    alone creates the entry. The nutrition participant page also offers HOME VISIT
    ENCOUNTER directly, beside NUTRITION ENCOUNTER. Follow Up options: 1 day, 3 Days, 1 Week,
    2 Weeks, No follow up; the helper always picks 1 day.
  - **Antenatal (CHW) → Antenatal Care pane.** Every CHW antenatal visit except postpartum has
    Follow Up in Next Steps. A danger sign makes Danger Signs' Save open Next Steps with a
    "refer to health center" warning: Send to Health Center, CHW Follow Up, Next ANC Visit, and
    no Health Education. The Send to Health Center form: `.yes-no.refer-to-hc`; Yes adds `hand-referral-form`
    and `accompany-to-hc`, No adds "Why not?" checkboxes (Client refused first).
  - **Well Child (CHW) → Immunization pane.** The child must be under two (`expectImmunizationFollowUp`), so a 2-year-old never lists. Danger Signs, Nutrition Assessment, then
    Immunizations answering **No** to each vaccine — `h.wellChild.completeImmunisation(page,
    { isChw: true })`; without `isChw` it answers Yes and gives the vaccines. Leave them
    unadministered: a child given everything gets a future date and **no entry**. "BEHIND" on the progress report means the
    entry will show. The entry is the `well_child_next_visit` that Next Steps saves
    (`h.wellChild.completeNextSteps`); without Next Steps there is none.
  - **A record that reaches the server late** (a CHW device, one fixture): upload a follow-up today, set `qaDateOffset` to −5 days, open the participant page (Home Visit, Well Child Visit, Subsequent Antenatal, Existing Acute Illness → Subsequent, TB/HIV Encounter all offered), start the encounter, set the offset back to 0, sync. The server gets a higher nid with an earlier date, as from an offline device.
  - The CHW Dashboard's Case Management "Acute Illness" card counts the Acute Illness pane's entries plus open suspected Tuberculosis follow-ups from an illness's last visit (2026-12-17: 5 + 2 = 7, same on develop and PR #2724). The Akanduga pane lists entries in name order.
- Tapping YES on an entry sets that follow-up's `field_date_concluded`, which takes the entry off
    the pane. Clearing it on the server and syncing lists the entry again.
- The server dates a resolution when the closing node arrives (`time()`, site time: `2026-12-15 14:53:09`), so a visit made on a shifted tablet date still resolves on the real day.
  Starting a Home Visit, a later acute illness visit or a later CHW antenatal visit resolves it, with no activity saved. For another day, set the raw value with `$node->revision = TRUE` and `node_save`;
  the device row's `date_concluded` follows after one sync. Main-menu Case Management icon: `.icon-task-case-management`; a CHW's filters start with All.
  - **Acute Illness (CHW, adult) → Acute Illness pane.** Fever + Chills; temperature 38.5;
    Malaria RDT positive, not pregnant → Uncomplicated Malaria; Next Steps: Coartem Yes and
    Follow Up "1 Day".

## Dashboards

- Main menu → DASHBOARDS (click handler on the card's `div.image`) opens "CHW SNAPSHOT" for the CHW's
  village. It shows a spinner until the server's statistics for the health centre exist. A fresh
  local server has none: run `ddev drush eval "hedley_stats_calculate_stats_for_health_center(4);"`
  (Nyange, ~1 s, synchronous; the `cache` row `sync_stats_general_4` gets a new `created`), then sync.
  Akanduga belongs to Nyange (nid 4).
- **Nurse dashboard**: the same card opens a menu of `.page-filters` buttons — Antenatal Care, Child
  Nutrition, Acute Illness, NCDs, Child Wellness, Group Education. Child Wellness → Nutrition
  ("PEDIATRICS") holds "# of Micro/Macrocephaly" and "Total Encounters Completed", all from server
  statistics, open visits included. A change shows only after upload, the recalculation and a sync.
  Child Wellness → Overview shows "# of Children Seen" and the ECD circles. `hedley_stats_calculate_stats_for_health_center(4)` recomputes them; the next sync brings them.
- The Case Management cards (Acute Illness, Home Visit, Antenatal Care) and Malaria/Covid/GI
  "Currently in Care" come from follow-ups on the tablet. They change as soon as a visit saves.
- Acute Illness page filters: Overview / COVID-19 / Malaria / Gastro. Malaria and Gastro show "Resolved Cases: Currently in Care" as `<resolved> : <in care>`; COVID-19 "Currently Under Care".
  The chosen month stays across these pages and after `syncAndWait` returns to the Dashboard.
- **A quiet village for counting**: Buhara (163, Nyange). Since PR #2724 it holds Qa2724 people: 7 Tuberculosis and 4 Acute Illness entries (2026-12-18), so read the starting counts first. Add it to Jojo's `field_villages`, sync, sign in at "Buhara at Nyange";
  every Case Management figure starts at 0, so each counts only the run's people. Akanduga on 2026-12-15: December 14 / 12 / 17, November 14 / 10 / 17, Malaria in care 11.
- Every other card, including the Antenatal Care page's With Danger Signs, comes from those
  server statistics. A new visit shows only after upload, the drush recalculation and a sync.
- Each statistics section has its own cache (prenatal, NCD, …). After overlaying a change to a builder such as `hedley_stats_get_prenatal_data`,
  clear it first: `hedley_stats_clear_caches_for_health_center(4, HEDLEY_STATS_PRENATAL); hedley_stats_calculate_stats_for_health_center(4);` (~1 s).
  Each recalculation gives a new hash, so the next sync downloads the data even when nothing changed; "Last updated" on the dashboard moves then.
- The tablet keeps the dashboard data as one IndexedDB `statistics` row, written by the client's encoder: a build switch keeps the old build's
  saved data until the next download. Prenatal encounters in it carry `encounter_type`, `send_to_hc`, `danger_signs` (and `referrals` since #2593).
- Nurse Antenatal Care page: 15 `.dashboard-card.chw` cards (New / Current / Within 4 Months, 4+ Visits, Health Center Deliveries, Hospital
  Referrals, then the diagnosis cards). NCDs › Diabetes and the CHW Snapshot also read the antenatal data. The local DB holds dozens of QA
  pregnancies a month, so compare with a server count of the same rule, or read the change a fixture makes.
- Cards are `.dashboard-card.chw` (`.header`, `.value`). The month label is
  `.month-selector .label`; previous month is `span.icon-back:not(.rotate-180)`, next is `.rotate-180`.
- Sub-pages: Antenatal Care / Child Nutrition / Acute Illness / Group Education buttons; Acute
  Illness has Overview / COVID-19 / Malaria / Gastro in `.page-filters`.
- Nurse Child Nutrition: main menu `.icon-task-dashboards` → `.page-filters button` "Child Nutrition" (charts page) → "Filters" → modal select Program Type (All, FBF, PMTCT,
  Sorwathe, ACHI, Community) → CLOSE. The statistics page (`.dashboards-links .ui.segment.stats`, below the charts) shows only with FBF: period buttons "This month" /
  "Last month" (`button.primary.ui.button`, `inactive` when off), cards, then `.fbf-beneficiaries table` (Total / New / Missed session / Malnourished × 0-5, 6-8, 9-11, 12-25) with
  Boys / Girls `.dashboard-filter`. Community adds a village select.
- FBF beneficiaries come from `pmtct_participant` nodes of FBF groups: `memberSince` is the node's `created` timestamp, graduation its `field_expected` value2. Setting
  `node.created` (`db_update`) moves a child's joining day; clear `sync_children_beneficiaries_stats_4*`, `sync_session_attendance_stats_4*` and `sync_case_management_stats_4*`
  (`cache_clear_all(<prefix>, 'cache', TRUE)`) before `hedley_stats_calculate_stats_for_health_center(4)`. A missed session is a FBF member with no measurement at any session
  of the month (`expected_date` = the month's 1st); malnourished last month is the case management month's z-score ≤ −2 or MUAC ≤ 12.5.
- The device's `statistics` row (`dbSync.statistics`) holds `children_beneficiaries.<program>` (`birth_date`, `created`, `graduation_date`), `missed_sessions`,
  `case_management.this_year.<program>` (z-scores by month number) and `stats_generated_date`: enough to work out a table's expected counts in the page.
- Monthly charts (Total Beneficiaries, Incidence; `.dashboards-monthly-chart` 0 and 1, tabs Stunting / Underweight / Wasting / MUAC): a month's malnourished children out of
  its enrolled plus measured children (since #2716). Bar height = 340 × value / (1.2 × max(3, largest bar)); rects in `g.data > g` run Jan..Dec, moderate then severe;
  y labels are `text[x="-9"]`. Until #2716, develop logs `"NaNpx"` errors for every empty month, `"Infinitypx"` when nobody was enrolled but someone was measured, and
  draws a filter with no children (Sorwathe) as half-height bars with no y labels. To weigh a child at a past month's session, the membership's `field_expected` start
  must be before that day, or Attendance does not list the mother.
- Chart months: the window is the 12 months up to the statistics' month; `case_management.this_year` keys months 1–12, plus 13 for the month before the window. Group
  measurements are dated by `field_date_measured`, so moving that date moves the child's month. Nutrition signs are stored as −3 (signs) / 3 (none); a null value is Neutral.
- ACHI memberships have no `field_expected` end, so the beneficiaries query never counts them as enrolled: give them an end date to make an ACHI child enrolled.
- Filters modal: Program select values `all`, `fbf`, `pmtct`, `sorwathe`, `achi`, `community`; the village select takes village uuids (Akanduga at Mbirima `203d9a2d…`,
  Nyaburira at Nyabuliba `3dc3ed4b…`, which has no children). CHW Jojo's Child Nutrition page opens on his village with no filter needed, and equals the nurse's
  Community filter for that village.

## Stock Management

- Main menu → STOCK MANAGEMENT (`h.stockManagement.navigateToStockManagement`). A fresh local
  database has no `stock_update` nodes, so the page shows empty months until stock is received.
- History lists the 12 months before the current one (newest first); each row's VIEW opens that
  month's details. Both pages have `.month-selector`; a hidden arrow is `visibility: hidden`.
- `completeReceiveStock` always dates the receipt today. Receive Stock's date picker reaches five
  years back, so a past month's receipt can be entered through the form with `h.common.setDate`.
- Details rows: `.pane.month-details .row:not(.header)`; the signature cell holds only an image,
  so a row's joined `textContent` ends in an empty cell.
  Cells: date, from/to, batch, expiry, received, issued, balance, months of stock, signature. Same-day rows come in no fixed order.
- Receive Stock: "What is the batch number?" (`input.form-input.batch-number`) and Observations (`textarea.form-input.textarea`) take any character, emoji included.
  With the person names they are the nurse's only free-text boxes on the Rwanda site. The server record is `stock_update` (`field_batch_number`, `field_notes`).
- Receive Stock's signature: typing the quantity adds "Months of Stock" when the centre has a consumption average (locally it has), and the pad then takes no ink.
  Sign and press Accept before the quantity. A receipt saved while the upload lane is in error uploads without its `signature` key, on any build.
- The page's three cards are `.dashboard-card` (`.header`, `.value`): MTD in, MTD out, Current Stock. A CHW's "MTD out" is the Aheza given this month
  to residents of the village, and shows without any stock received. The local `stock_management_village` flag was off on 2026-12-01 and was set to 1.
- Aheza fixture (CHW, ~12 s): `h.familyNutrition.createMotherAndNavigateToPersonPage`, `continueToParticipantPage`, `startFamilyNutritionEncounter`,
  `completeAhezaMother(page, { amount })`, `completeMuac`, `endFamilyNutritionEncounter`, which lands on the main menu. Server: `aheza_mother`, `field_distributed_amount`.

## Statistical Queries (admin)

- Village scope: `/admin/reports/statistical-queries/demographics/<province>/<district>/<sector>/<cell>/<village>`.
  It reads each person's `field_reports_data` as the page loads, so a recomputed person shows on reload.
  Global, province, district and health-centre scopes use precomputed data.
- Reached through the menu `/admin/reports/statistical-queries`: Scope select `all` / `demographics` / `hc`, then
  cascading selects (by label: Amajyaruguru → Gakenke → Coko → Mbirima → Akanduga; or Nyange Health Center), then
  the Load Data button in `.actions`. Results carry New Scope and a Report Type select.
- **Nutrition report**: eight tables, last 12 complete months (quarters, years for incidence), no date range. Large
  scopes read `report_data` nodes (`field_reports_data` JSON `nutrition_report_data`), one per province, district,
  health centre and Global. Build them: `generate-data-for-all.php` (person data, ~14 s locally), then
  `recalculate-large-datasets.php` (~15 s), both under `hedley_reports/scripts/`. A fresh local DB has neither.
- A person's nutrition encounter in `field_reports_data` reads `date stunting_z,underweight_z,wasting_z,muac,sign`
  (`individual.nutrition`); well-child ones are `date|…|`. Expected report counts can be worked out from these.
- Other reports need a start and end date before they render (`h.reports.setDateRange`). Download CSV fires a
  Playwright `download` event (`page.waitForEvent('download')`).
  The end date's calendar starts at the start date: earlier days, the previous month's tail included, are `td.date-selector--disabled`.
  Each tap in a calendar sets the date at once; only its SAVE closes it, and the report is not drawn while it is open.
  At a health-centre scope an incomplete range shows only the note "The selected scope may contain a large number of patients…".
  Locally the report data stopped at November 2026 (2026-12-21): December ranges read zeros until `generate-data-for-all.php` runs.
- Village scope opens directly at `/admin/reports/statistical-queries/demographics/Amajyaruguru/Gakenke/Coko/Mbirima/Akanduga`; its Nutrition report
  is computed on the page, while the Nyange Health Center scope's reads "prepared overnight, and is not ready yet" until large datasets are built.
- Admin pages lay out 960 px+ wide: at the driver's 820 px the right columns of the 12-month tables are cut off.
  `page.setViewportSize({ width: 1280, height: 1000 })` shows them, in the video too.
- A server-only PR (module, compiled `hedley_general/js/elm-main.js`, `elm.css`) is live once the files are
  overlaid in the main tree and `ddev drush cc all` runs; gulp is not involved. Leave `server/elm/src` alone.
  For an admin Elm change the bundle alone is enough; check the page's `script[src*=elm-main]` text holds a string the PR adds.
- **Report downloads**: Statistical Queries, Completion and the Scoreboard each POST `/api/reports-data` (`app_type` `reports` / `completion` / `scoreboard`,
  `base_revision`, the scope) until `data.total_remaining` is 0; the reply also holds `data.batch` and `data.last`. A batch is 50,000 records, so local data
  comes in one. Meanwhile the page shows `.sync-placeholder` (`.sync-status`, `.explanation`, `.progress`) and no inputs; it is removed when the download ends.
- A second batch without more data: in `page.route('**/api/reports-data')`, `route.fetch()` the first reply and fulfil it with half of `batch`, `last` = the last
  kept record's `id` and `total_remaining` = the rest (Statistical Queries records carry `id`, and the server sends what follows). Completion and Scoreboard
  records have no id: set only `total_remaining`; the real second reply is then empty.
- Real server errors for that request: `route.continue({ postData })` without `app_type` gives a 400 with a JSON `title`; `route.continue({ url: <missing path> })`
  a 404 with no status text (the site answers over HTTP/2). `route.fulfill({ status })` always adds a status text ("Gateway Timeout").
- Scope menus: `.page-content select.select-input` in order, then the button in `.actions` (Load Data; the Scoreboard's is Generate Report). The Scoreboard menu is
  `/admin/reports/aggregated-ncda` (Province, District, … ; a district is enough). Its data is empty until
  `ddev drush scr profiles/hedley/modules/custom/hedley_ncda/scripts/generate-data-for-all.php` runs (~20 s, 338 children on 2026-12-03).
  The province option reads "Umujyi wa kigali". The year arrows are `.year-selector svg` (first = previous year), the year `.year-selector .label`.
  Locally the `hedley_ncda_calculate_ncda_data` queue is never worked (454 items waiting on 2026-12-21), so a child's scoreboard figures are stale after a tablet save until that function runs.
  For a one-child scope, move the child's five address fields to an empty village (Mataba, Rubona under Gasabo › Jali › Nyabuliba held only PR #2742 fixtures on 2026-12-21).
  A moved child leaves the CHW's search: move it back to Akanduga and pair a new device before reopening its forms.
  One child: `hedley_ncda_calculate_aggregated_data_for_person(node_load($nid, NULL, TRUE))`. Its `edd_date` is the pregnancy's (`field_newborn`)
  `field_expected_date_concluded`, else the birth date; a CHW postpartum-only pregnancy has no EDD. "Iron during pregnancy" is
  `ncda.pane1.row2`, true only for "taken it as per guidance" Yes.
- Sign in with `h.reports.drupalLogin(page)`. Pick the report with the first `select.select-input`
  (`prenatal-contacts` is ANC Contact), then `h.reports.setDateRange`. Read rows with
  `h.reports.readPrenatalContactsTable` and `findSimpleRow`.
- Recompute one person: `hedley_reports_calculate_aggregated_data_for_person(node_load($nid, NULL, TRUE))`
  in a script run by `ddev drush scr`. The script must sit under `server/www/` (container path
  `/var/www/html/server/www/…`); delete it afterwards.
- **Completion report**: `/admin/reports/completion/health-center/4` (`h.reports.navigateToCompletionReportPage`, then type, Taken By, dates).
  It sums each encounter's stored `field_reports_data` (`expected|completed` codes; the mapping is in `hedley_reports_generate_completion_data_for_prenatal`).
  Rebuild one pregnancy with that function (`node_load($participant)`, `FALSE`). A narrow date range then shows only the run's fixtures.
  For a whole type: `ddev drush scr profiles/hedley/modules/custom/hedley_reports/scripts/completion-generate-<type>-data.php`.
  The prenatal script stops at pregnancies 12610 and 12629 (encounters 12611 and 12641 share a UUID locally): loop over the pregnancies with a try/catch instead (~10 s for 454).
  HIV and Tuberculosis visits hold no completion data locally until that runs. A visit where nothing expected was completed is left out of the report.
- **Historical Child** (`/admin/measurement-historical-child`): group-session child measurements with child and parent names. Filters `#edit-title` (child),
  `#edit-title-1` (mother); the date range opens on 1 Apr–31 Dec 2025, so set both years (`#edit-field-date-measured-value-min-year`) before Apply.
  Export CSV (`a.use-ajax`) queues `export_view`: run `ddev drush advancedqueue-process-queue export_view --timeout=6`, then read the newest
  `private://hedley_view_export/…csv` (`file_managed`) at `/system/files/hedley_view_export/<name>` with `fetch` in the admin page. It is the only view with this export.
- Prenatal data sits under `individual.antenatal`. Each encounter is `date|nurse|<diagnosis codes>|<indicator codes>`;
  the codes are in `hedley_reports_prenatal_*_mapping()` (for example `h` is intra-uterine death).

## Admin content lists (admin)

- Lists: `admin/content/children`, `/mothers`, `/sessions` (Group Encounters), `/measurements`, `/clinics` (Groups), `/nurses`, `admin/measurement-historical-mother`,
  `admin/measurement-historical-child`, `admin/ledger/<child nid>`, and the general `admin/content`. Views `admin_views`, `historical_child`, `ledger`; `admin/content` is `admin_views_node`.
- Filters: Children `#edit-child-name`, `#edit-mother-name`; Mothers `#edit-mother-name`; Historical Mother `#edit-title-1`; Content `#edit-title`. Apply is
  `.views-exposed-form input[value=Apply]`. Rows are `.view-content table tbody tr`. Lists page by 50 with a lite pager that always shows "next".
- A Group Encounters row's "Measurements" link opens `admin/content/measurements/<session nid>`: that encounter's rows (no person names). A Children row's "ledger" link opens the ledger.
- CSV: the feed icon (`a[href*="childs/csv"]`, `mothers/csv`, `sessions/csv`, `measurements/csv`, `clinics/csv`) downloads at once (Playwright `download`). The link carries the list's
  filter, and a name filter gives a file with only the header (develop, 2026-12-07). The reply is cached 60 s by the browser.
- Mothers' "Children" figure is children × group enrolments (two children in a group read 4). The ledger's MUAC column is not tied to the child: it showed another child's MUAC of the same encounter.
- Marking deleted: Content page, tick the row, Operations "Mark as deleted", Execute (no confirm step); or the node's edit form, `#edit-field-deleted-und`, Save. By drush:
  `hedley_admin_mark_as_deleted_action(node_load($nid))`. Restoring is the edit form with Deleted unticked. Deleting a person also marks their relationships and group enrolments;
  restoring the person leaves those deleted (B-687), so the restored child shows no mother.
- Every local node of the listed types has a `field_deleted` row (0 from the tablet and the migration alike), so "flag never set" cannot be reached locally.
- A group-encounter family (`createMotherOnAttendancePage` + `addChildToMother`) gets an attendance record, so the mother cannot be marked deleted. A family registered from the
  Participant Directory has none: "Register a new participant", then the person page's `.add-participant-icon`; on the Relationship page Save stays off until a group is picked
  in the "Add to Group" select, so `addChildToMother` times out there. The same icon with a search links an existing child to a second parent.
- Nurse groups by programme: FBF has Nyange I, PMTCT has Nyagne II; opening a group creates today's session node.
- Add Village (`/node/add/village`, edit `/node/<nid>/edit`): five text inputs `#edit-field-<province|district|sector|cell|village>-und-0-value`, Health Center autocomplete (type `Nyange Health Center (4)`),
  Published `#edit-status` behind the "Publishing options" vertical tab. No title field: the title is "<village> at <cell>" as typed. Errors: `.messages.error`, the field `input.error`.
  Every new village, draft or not, gets "<title> CHW group" (Groups list) holding its residents. Unpublishing needs super user mode. Since #2699 a published village's address (case ignored, any centre) is refused.
- Village fixtures: Umujyi wa Kigali › Gasabo › Jali › Nyabuliba (Nyaburira, Rubona, Byimana, Kirehe, Nyarurembo, Mataba), Agateko › Byimana, Buhiza › Gatare, Nkusi, Nyakabungo are on the
  location list. PR #2699's develop twins (Nyaburira ×3 + draft, Kirehe ×2) stay there. Since PR #2705, Nyabuliba's Nyaburira, Kirehe, Byimana and Nyarurembo
  each hold one QA child (`E2ETest Qa2705…`); Rubona, Mataba and the others have no residents.

## HealthyStart dashboards (admin)

- `/admin/reports/dashboards/facility` and `/program`, behind `hedley_admin_feature_healthy_start_enabled`.
  The first cohort date is `hedley_admin_healthy_start_first_cohort_date` (YYYY-MM-DD). Only pregnancies
  created on or after it get a record, so setting it to the run's day leaves older QA data out.
- Each pregnancy (`individual_participant`) holds its record in `field_reports_data`. Saves queue
  `hedley_reports_calculate_dashboard_data`, one item per pregnancy. Drain it with
  `ddev drush advancedqueue-process-queue hedley_reports_calculate_dashboard_data --timeout=30`;
  it finishes at once but then idles until the timeout.
- Sign in without a password: `ddev drush uli --uri=https://ihangane.ddev.site:4443` gives a one-time
  link, for Chrome or the QA driver's own page. A role-only user lands on its dashboard.
- Selects: `#filter-facility-site|time`, `#filter-program-location|site|time`, `select[id^=trend-kpi]`.
  Blocks are `#kpi-block-<id>`; a click opens `#dashboard-drill-down`. Facility opens on the first site by name (Muhondo).
- At the driver's 820 px the admin theme lays pages out 960 px wide, Statistical Queries too.
- Moving a person to another centre on the server: set the person's `field_shards`, then
  `hedley_patient_recalculate_shards_for_person_content($nid)`; the pregnancy and visits follow.

## The QA driver

- State lives in `client/qa-recordings/.driver/` (gitignored): `profile/` (the browser
  profile, so pairing survives a restart), `shots/`, `last-url`, `driver.log`.
- Two tablets with one driver: `setOffline(true)`, enter the data, `stop`, move `profile/` aside, `start --fresh` for tablet 2.
  Then `stop`, put the first `profile/` back and `start`: tablet 1 is online again and uploads (#2818).
- Viewport, device metrics and timezone match the e2e recordings: iPad Mini user agent,
  820×1024 at scale 1, mouse input, UTC. The app lays pages out 800 px wide
  (`<meta name="viewport" content="width=800">`), so at iPad Mini's own 768 px the right
  32 px fall outside the view.
- The browser is headless unless started with `--watch`. On a 1080 px screen a visible
  window is only ~960 px tall inside, and the screencast — the video — keeps only that part.
- Location: `page.context().grantPermissions(['geolocation'], { origin: 'http://localhost:3000' })`
  plus `setGeolocation({ latitude, longitude })` gives a fix; `clearPermissions()` makes the request
  fail as denied. Chromium caches fixes (see pitfalls).
- Commands run one at a time. `qa.sh` waits up to 600 s for a reply (`QA_TIMEOUT`); a long
  wait inside a command (`syncAndWait` allows 300 s) needs the Bash call's own timeout raised.
- A command body can run shell steps: `const cp = await import('node:child_process'); cp.execSync('cd /var/www/html/ihangane && ddev drush …')`.
  That keeps a drush step (a queue run) inside one recording.
- A driver started from a worktree loads that worktree's helpers, which is how to try a new
  helper before it merges. Start it with `E2E_DDEV_PROJECT=/var/www/html/ihangane`, or the
  drush-backed helpers (`qa.freshDevice`, backdating) run `ddev` inside the worktree and fail.
- **Running the app on another date.** Once per driver session, `page.addInitScript` a function
  that replaces `window.Date` with a subclass adding `localStorage.qaDateOffset` ms to `now()` and
  to `new Date()`. Set the offset, then `page.goto('/')` plus `page.reload()`, since a hash-only
  goto does not reload. Measurements and visits then carry that date, and the backend stores
  it. The service worker keeps the real date (see pitfalls); `page.clock` must not be used.
  A shift of more than a year into the past works. Queued saves still upload once the offset is back to 0.
  A subclass that reads `localStorage.qaDateOffset` on every `now()` call takes a new offset without a reload: the
  app's clock picks it up within 10 s (its Tick). Moving it +6.5 min passed the five-minute forget in one step.
- A PR whose branch is behind develop, or stacked on another PR: build its tree with `git merge-tree --write-tree origin/develop origin/<branch>`
  and `git checkout <tree> -- <files>`; the control tree merges develop with the parent branch.
  When that merge conflicts, overlay every `client/src` file that differs between HEAD and the PR tip (`git diff --name-only HEAD <branch>`).
  A conflict only in a `Test.elm` does not matter: overlay the app files from the tree; gulp never builds tests.
  Then restore them all; develop stays the control while its own changes since the base change no behaviour.
- The main tree starts a run on `develop`, so a develop control is cheapest before the overlay:
  record it on the served build, then overlay and wait for gulp once. For a change only to what a page shows, one fixture can
  serve both builds: overlay, build and read on the PR, restore the files (needed anyway), wait for gulp, activate the update in the same driver, read again.
- On a re-test, a hold row's control is the PR at the commit QA last tested, not `develop`: overlay that commit's files, wait for gulp,
  run the hold rows, then overlay the head. Fix rows keep `develop` as their control. Both overlays rebuilt `Main.js` in under 90 s (PR #2556).
- After an overlay, gulp copies `app.js` at once, but `Main.js` takes about 2.5 minutes to rebuild (a three-file Elm change once took
  seconds). Wait until `grep -F` finds a name from the overlay in `client/serve/Main.js`.
- The service worker precaches the bundle as `Main.js?__WB_REVISION__=<hash>`, so `caches.match('/Main.js')` finds nothing. To read the
  browser's cached build, walk `caches.keys()` and each cache's `keys()` for a URL matching `Main.js`.
- Only a caller that can read `.driver/token` (owner-only, new each start) can send commands;
  requests from a browser page are refused.
- `qa.freshDevice()` can fail once with "Navigation … interrupted by another navigation" on a fresh
  profile; running it again pairs normally.
- A PR's own e2e spec can be recorded instead of driven: `RECORD=1 EHEZA_SITE=rwanda ./node_modules/.bin/playwright test <spec>` from `client/`
  runs headed on the user's display and keeps each test's `video.mp4` under `client/e2e-recordings/<run>/`. Copy them into
  `client/qa-recordings/<pr>/` under `qa-<pr>-…` names to attach. The newborn spec's two tests made 1.7 MB and 3.6 MB videos.
- A CHW's Next Steps page survives `page.reload()` with the village kept, so a saved Send to Health Center form is reopened after a reload without leaving the page;
  the nurse's forms are reopened through the participant page (wait 5 s there, pitfalls) or Case Management.
- `gh pr comment --attach` took 19 videos (20 MB together) in one call and rendered 19 players (gh 2.105).
- Measured: empty profile → paired, signed in and synced in ~10 s; register a woman, open a
  first ANC encounter and reach the Random Blood Sugar tab, while recording, in ~17 s.
- **Two tablets, one driver**: stop the driver, move `.driver/profile` aside as `profile-<pr>-<name>`, move the other one in and start without `--fresh`. Pairing, clock offset and data survive.
  Cut `/api/sync` in the page before the app loads to keep a tablet behind the server. Set `syncSpeed` `offline` to 3000, or the first retry after reconnecting takes up to 2 minutes.

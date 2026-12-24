# Report reviews

One row per review of a QA report. The loop adds the row when it sets the label; the re-test
a review sent back fills in the last column.

After ten rows they say whether the review finds real gaps: how many reports it sent back,
and how many of its findings the re-test confirmed.

| PR | Date | Verdict | Findings | What each finding turned out to be |
|---|---|---|---|---|
| #2723 | 2026-12-18 | approved | none | — |
| #2724 | 2026-12-18 | incomplete | 1. Qa2724PrE's malaria entry leaves the Acute Illness pane between tests 5 and 11 unexplained (rows 4, 9, 11; also test 9's time and PrB). 2. Test 5 never shows PrS's suspicion is dated on the visit day | 1. Right: the entry is dropped five minutes after the patient's page was last open, on develop too (pre-existing, issue drafted); PrB was closed in test 11's preparation; test 9 ran before the PR's patients existed. 2. Right: evidence gap, re-recorded with "Began: 18/12/2026" |
| #2724 | 2026-12-18 | approved | none (re-test report; notes only: test 9 moment 0:28 shows the main menu, Device Status is at 0:31) | — |
| #2729 | 2026-12-20 | approved | none (notes only: no man's record run, the shared fetch has no gender condition; some videos run past their indexed length) | — |
| #2732 | 2026-12-20 | incomplete | 1. The new "sessions still loading" branch of Group Assessment (`GroupEncounterTypes/View.elm` `_ -> Nothing`) has no row and no unit test. 2. Five non-test files but only two hold rows (6, 9), with no line saying why nothing else qualifies | 1. Right: a coverage gap, now row 12 (sessions answer held back after a reload; taps do nothing, then open today's session, none added). It passed, so no defect. 2. Right: a coverage gap, now hold row 13 (earlier visit's Hemoglobin 12 from lab history), same as develop |
| #2732 | 2026-12-20 | approved | none (re-test report; notes only: Syphilis, Hepatitis B and blood group could be named under "not covered"; row 11's starting session set up off video; row 12 opens with a leftover overlay) | — |
| #2739 | 2026-12-21 | approved | none (notes only: test 4's month change moves the selection from 15 Dec to 15 Nov before 10 is tapped; tests 1–2 open on a leftover frame) | — |
| #2742 | 2026-12-21 | incomplete | 1. No row checks the admin aggregated NCDA scoreboard (`hedley_ncda.module` reads the five follow-up signs), which the issue names as the second place the wrong answer shows; the report lists it as not covered, with no recorded decision to leave it out | 1. Right: a coverage gap, now rows 12 (fix, with a develop control village) and 13 (boundary, develop record resaved on the PR). Both passed: the scoreboard counts no follow-up under a main No; develop's record counted in all five rows |
| #2740 | 2026-12-21 | approved | none (notes only: postpartum route not run; icon boundary, same-day outcome and CHW view rest on unit tests; develop runs unrecorded) | — |
| #2741 | 2026-12-21 | incomplete | 1. Rows 7 and 8 ("nothing more after three doses") dated dose 3 only 20 days before the test day, so dose 4 was not yet due and the empty form (0/0) cannot tell three doses from four; row 8 is the only check of a dose on day 14 | 1. Right: an evidence gap, not a defect. Re-run on new children with dose 3 41 days (row 7) and 46 days (row 8) before the test day, past dose 4's due date: both still asked nothing more (three doses); row 7 same as develop, row 8 set against test 2's day-13 child, which asked dose 4 with the same dates |
| #2742 | 2026-12-21 | incomplete (2nd; QA Blocked) | 1. Test 13 video stops at the server record (0:38.8) before the admin scoreboard, so "Rubona reads 0 in the five rows after the PR save" has no frame behind it | 1. Settled by a person: approved and merged 2026-12-22, with no new QA report after this review |
| #2741 | 2026-12-21 | approved | none (re-test report; notes only: proof-1 server records and develop side of row 7 rest on the report) | — |
| #2750 | 2026-12-22 | approved | none (notes only: Case Management reload has no video, as the report says; the CHW five-minute wait rests on a unit test the report does not name) | — |
| #2751 | 2026-12-22 | approved | none (notes only: row 5 video ends before its last Health Education check, which test 10 shows; the re-pairing video does not open the records of tests 2, 6, 7 and 9; the report does not explain the `Decoder.elm` change) | — |
| #2752 | 2026-12-22 | approved | none (notes only: develop side of rows 3–5 and 7–10, the server records and the error channel rest on the report) | — |
| #2757 | 2026-12-23 | approved | none (notes only: develop side of the comparisons, the server queries, row 19 and the empty same-day visit of rows 9 and 10 rest on the report) | — |
| #2758 | 2026-12-23 | approved | none (notes only: row 4 reopens Diagnostics with the browser Back button; develop side, server queries, builds and error channel rest on the report) | — |
| #2759 | 2026-12-23 | approved | none (notes only: develop side of rows 3 and 6–8 and the error channel rest on the report; the "Not Found" child after pairing is reported without naming a backlog item) | — |
| #2767 | 2026-12-24 | incomplete | 1. No row for a first download that arrives in several parts: the group list may be read before all groups have arrived, and is not read again. | 1. Right about the missing row, not about a defect: now boundary rows 11 and 12, both PASS. Groups never come in the general download but with the health centre's; the list is read before any arrives, and each is added to it (general in 3 parts, health centre in 34) |
| #2768 | 2026-12-24 | incomplete | 1. No row for the antenatal form that updates a blood sugar result still outstanding from an earlier visit (`updateLabsHistory`), the fifth caller of the reworked blood sugar check; the report does not declare it uncovered. | (filled in after the re-test) |
| #2767 | 2026-12-24 | approved | none (notes only: the server records of rows 3 and 6, the download itself in row 8, the develop side of rows 7, 8 and 10 and the error channel rest on the report) | — |

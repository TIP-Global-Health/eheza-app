module Pages.Prenatal.Test exposing (all)

import AssocList
import Backend.Entities exposing (IndividualEncounterParticipantId, PrenatalEncounterId)
import Backend.IndividualEncounterParticipant.Model
    exposing
        ( IndividualEncounterParticipant
        , IndividualEncounterParticipantOutcome(..)
        , IndividualEncounterType(..)
        , PregnancyOutcome(..)
        )
import Backend.Measurement.Decoder exposing (decodePrenatalSendToHc)
import Backend.Measurement.Encoder exposing (encodePrenatalSendToHC)
import Backend.Measurement.Model
    exposing
        ( CSectionScar(..)
        , FetalPresentation(..)
        , HeightInCm(..)
        , LaboratoryTest(..)
        , LabsResultsReviewState(..)
        , NonReferralSign(..)
        , ObstetricalExamValue
        , PhaseRecorded
        , PrenatalMeasurements
        , PrenatalReferralValue
        , ReasonForNonReferral(..)
        , ReferToFacilitySign(..)
        , ReferralFacility(..)
        , SendToHCSign(..)
        , emptyPrenatalMeasurements
        )
import Backend.Measurement.Utils exposing (getCurrentReasonForNonReferral)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.PrenatalActivity.Model exposing (HighSeverityAlert(..), ObstetricalDiagnosis(..), PrenatalActivity(..), PrenatalRecurrentActivity(..))
import Backend.PrenatalActivity.Utils exposing (generateHighSeverityAlertData)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter, PrenatalEncounterType(..), PrenatalProgressReportInitiator(..), emptyPrenatalEncounter)
import Backend.PrenatalEncounter.Types exposing (PrenatalDiagnosis(..))
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Json.Decode
import Json.Encode
import Maybe.Extra
import Pages.Page exposing (Page(..), UserPage(..))
import Pages.Prenatal.Activity.Model as Initial
import Pages.Prenatal.Activity.Types exposing (NextStepsTask(..))
import Pages.Prenatal.Activity.Update as ActivityUpdate
import Pages.Prenatal.Activity.Utils exposing (generatePrenatalDiagnosesForNurse, resolveNextStepsTasks, resolveWaitReasons)
import Pages.Prenatal.Encounter.Utils exposing (generateObstetricalDiagnosisAlertData)
import Pages.Prenatal.Model exposing (AssembledData, PrenatalEncounterPhase(..), PreviousEncounterData, ReferralForm, emptyReferralForm)
import Pages.Prenatal.Participant.Model exposing (ChwVisitButtons, NurseVisitButtons)
import Pages.Prenatal.Participant.Utils exposing (isPregnancyActive, pregnancyConcludedInTodaysPostpartumVisit, resolveChwVisitButtons, resolveNurseVisitButtons, resolveShownPregnancy)
import Pages.Prenatal.RecurrentActivity.Model as Recurrent
import Pages.Prenatal.RecurrentActivity.Update as RecurrentUpdate
import Pages.Prenatal.RecurrentActivity.Utils
import Pages.Prenatal.Utils
    exposing
        ( marginalBloodPressureCondition
        , prenatalPhaseOnPage
        , referralFormWithDefaultInitialPhase
        , referralFormWithDefaultRecurrentPhase
        , toPrenatalReferralValueWithDefaultInitialPhase
        , toPrenatalReferralValueWithDefaultRecurrentPhase
        , vitalsRecheckAllowed
        )
import RemoteData
import Restful.Endpoint exposing (fromEntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures
import Time
import Translate.Model exposing (Language(..))



-- marginalBloodPressureCondition flags "marginal" (elevated but not yet severe)
-- blood pressure in pregnancy. Oracle: the pregnancy-hypertension bands --
-- elevated at >=140/90, severe at >=160/110 -- so the marginal band is
-- systolic 140-159 OR diastolic 90-109.
--
-- NOTE: the argument order is (diastolic, systolic) -- the reverse of the usual
-- systolic-first convention, a footgun for callers. Tests pass args in that
-- order and label them explicitly.


marginalBloodPressureConditionTest : Test
marginalBloodPressureConditionTest =
    describe "marginalBloodPressureCondition (args: dia, sys)"
        [ test "normal 80/130 (dia/sys) -> False" <|
            \_ -> marginalBloodPressureCondition 80 130 |> Expect.equal False

        -- Diastolic band, systolic held normal (130).
        , test "dia 89 -> False (below band)" <|
            \_ -> marginalBloodPressureCondition 89 130 |> Expect.equal False
        , test "dia 90 -> True (bottom of marginal band)" <|
            \_ -> marginalBloodPressureCondition 90 130 |> Expect.equal True
        , test "dia 109 -> True (top of marginal band)" <|
            \_ -> marginalBloodPressureCondition 109 130 |> Expect.equal True
        , test "dia 110 -> False (severe threshold; no longer marginal)" <|
            \_ -> marginalBloodPressureCondition 110 130 |> Expect.equal False

        -- Systolic band, diastolic held normal (80).
        , test "sys 139 -> False (below band)" <|
            \_ -> marginalBloodPressureCondition 80 139 |> Expect.equal False
        , test "sys 140 -> True (bottom of marginal band)" <|
            \_ -> marginalBloodPressureCondition 80 140 |> Expect.equal True
        , test "sys 159 -> True (top of marginal band)" <|
            \_ -> marginalBloodPressureCondition 80 159 |> Expect.equal True
        , test "sys 160 -> False (severe threshold; no longer marginal)" <|
            \_ -> marginalBloodPressureCondition 80 160 |> Expect.equal False

        -- Both readings in the marginal band.
        , test "both marginal (95/145) -> True" <|
            \_ -> marginalBloodPressureCondition 95 145 |> Expect.equal True

        -- OR quirk: one reading is already SEVERE while the other is marginal,
        -- and the function still returns True. It does not exclude severe BP on
        -- its own -- callers must check the severe (>=160/110) condition first.
        , test "severe sys 170 + marginal dia 95 -> True [CODE: severe checked elsewhere]" <|
            \_ -> marginalBloodPressureCondition 95 170 |> Expect.equal True
        , test "severe dia 120 + marginal sys 145 -> True [CODE: severe checked elsewhere]" <|
            \_ -> marginalBloodPressureCondition 120 145 |> Expect.equal True
        ]


currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2026 Time.Jun 1


{-| An antenatal participant registered `days` before `currentDate`, with no
EDD, no end date and no outcome -- the shape of an undated pregnancy.
-}
pregnancyRegisteredDaysAgo : Int -> IndividualEncounterParticipant
pregnancyRegisteredDaysAgo days =
    TestFixtures.testParticipant (Date.add Date.Days -days currentDate) AntenatalEncounter



-- A pregnancy stays active until 92 days past its EDD. When EDD was never
-- recorded, it is estimated as registration date + 280 days (pregnancy
-- duration), so an undated pregnancy expires 372 days after registration.


isPregnancyActiveTest : Test
isPregnancyActiveTest =
    describe "isPregnancyActive"
        [ test "concluded (end date + outcome) -> False" <|
            \_ ->
                let
                    participant =
                        pregnancyRegisteredDaysAgo 100
                in
                isPregnancyActive currentDate
                    { participant
                        | endDate = Just currentDate
                        , outcome = Just (Pregnancy OutcomeLiveAtTerm)
                    }
                    |> Expect.equal False

        -- EDD recorded: the 92 day grace period, unchanged.
        , test "EDD 91 days overdue -> True (within grace period)" <|
            \_ ->
                let
                    participant =
                        pregnancyRegisteredDaysAgo 300
                in
                isPregnancyActive currentDate
                    { participant | eddDate = Just (Date.add Date.Days -91 currentDate) }
                    |> Expect.equal True
        , test "EDD 92 days overdue -> False (grace period elapsed)" <|
            \_ ->
                let
                    participant =
                        pregnancyRegisteredDaysAgo 300
                in
                isPregnancyActive currentDate
                    { participant | eddDate = Just (Date.add Date.Days -92 currentDate) }
                    |> Expect.equal False

        -- No EDD: expiry is estimated from the registration date.
        , test "no EDD, registered today -> True" <|
            \_ -> isPregnancyActive currentDate (pregnancyRegisteredDaysAgo 0) |> Expect.equal True
        , test "no EDD, registered 371 days ago -> True (last active day)" <|
            \_ -> isPregnancyActive currentDate (pregnancyRegisteredDaysAgo 371) |> Expect.equal True
        , test "no EDD, registered 372 days ago -> False (280 + 92)" <|
            \_ -> isPregnancyActive currentDate (pregnancyRegisteredDaysAgo 372) |> Expect.equal False
        , test "no EDD, registered 5 years ago -> False" <|
            \_ -> isPregnancyActive currentDate (pregnancyRegisteredDaysAgo 1825) |> Expect.equal False
        ]


{-| A pregnancy whose outcome was recorded `days` before `currentDate`.
-}
pregnancyConcludedDaysAgo : Int -> IndividualEncounterParticipant
pregnancyConcludedDaysAgo days =
    let
        participant =
            pregnancyRegisteredDaysAgo 200
    in
    { participant
        | endDate = Just (Date.add Date.Days -days currentDate)
        , outcome = Just (Pregnancy OutcomeLiveAtTerm)
    }


visitStartedDaysAgo : Int -> PrenatalEncounterType -> PrenatalEncounter
visitStartedDaysAgo days encounterType =
    emptyPrenatalEncounter (toEntityUuid "pregnancy") (Date.add Date.Days -days currentDate) encounterType Nothing


{-| A visit started and ended `days` before `currentDate`.
-}
visitEndedDaysAgo : Int -> PrenatalEncounterType -> PrenatalEncounter
visitEndedDaysAgo days encounterType =
    let
        visit =
            visitStartedDaysAgo days encounterType
    in
    { visit | endDate = Just visit.startDate }



-- The participant page keeps a pregnancy concluded today only for the role
-- whose postpartum visit is still open or ended today; otherwise as before.


pregnancyConcludedInTodaysPostpartumVisitTest : Test
pregnancyConcludedInTodaysPostpartumVisitTest =
    let
        isNurse =
            False

        isChw =
            True
    in
    describe "pregnancyConcludedInTodaysPostpartumVisit"
        [ test "nurse, outcome today inside today's nurse postpartum visit -> True" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 0 NursePostpartumEncounter ]
                    |> Expect.equal True
        , test "CHW, outcome today inside today's CHW postpartum visit -> True" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isChw (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 0 ChwPostpartumEncounter ]
                    |> Expect.equal True
        , test "earlier visits do not get in the way -> True" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate
                    isNurse
                    (pregnancyConcludedDaysAgo 0)
                    [ visitStartedDaysAgo 0 NursePostpartumEncounter, visitStartedDaysAgo 30 NurseEncounter ]
                    |> Expect.equal True
        , test "CHW viewing a nurse postpartum visit -> False (other role)" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isChw (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 0 NursePostpartumEncounter ]
                    |> Expect.equal False
        , test "nurse viewing a CHW postpartum visit -> False (other role)" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 0 ChwPostpartumEncounter ]
                    |> Expect.equal False
        , test "outcome today in a visit opened yesterday and still open -> True" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 1 NursePostpartumEncounter ]
                    |> Expect.equal True
        , test "outcome today, postpartum visit ended today -> True" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isChw (pregnancyConcludedDaysAgo 0) [ visitEndedDaysAgo 0 ChwPostpartumEncounter ]
                    |> Expect.equal True
        , test "outcome today, postpartum visit ended yesterday -> False" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 0) [ visitEndedDaysAgo 1 NursePostpartumEncounter ]
                    |> Expect.equal False
        , test "outcome today after an antenatal visit only -> False" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 0 NurseEncounter ]
                    |> Expect.equal False
        , test "outcome today with no visit today (CHW warning popup) -> False" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isChw (pregnancyConcludedDaysAgo 0) [ visitStartedDaysAgo 40 ChwFirstEncounter ]
                    |> Expect.equal False
        , test "outcome recorded yesterday -> False" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyConcludedDaysAgo 1) [ visitStartedDaysAgo 0 NursePostpartumEncounter ]
                    |> Expect.equal False
        , test "no outcome recorded -> False" <|
            \_ ->
                pregnancyConcludedInTodaysPostpartumVisit currentDate isNurse (pregnancyRegisteredDaysAgo 200) [ visitStartedDaysAgo 0 NursePostpartumEncounter ]
                    |> Expect.equal False
        ]


{-| Participants keyed by id, in the order the device loaded them.
-}
participants : List ( String, IndividualEncounterParticipant ) -> AssocList.Dict IndividualEncounterParticipantId IndividualEncounterParticipant
participants =
    List.map (Tuple.mapFirst toEntityUuid) >> AssocList.fromList


{-| The id of the pregnancy the participant page shows.
-}
shownPregnancyId : (IndividualEncounterParticipantId -> List ( PrenatalEncounterId, PrenatalEncounter )) -> List ( String, IndividualEncounterParticipant ) -> Maybe String
shownPregnancyId encountersFor loaded =
    resolveShownPregnancy currentDate False encountersFor (participants loaded)
        |> Maybe.map (.sessionId >> fromEntityUuid)


{-| An old pregnancy that gained an EDD after it expired, loaded before the
pregnancy opened today, and a child's visit.
-}
twoActivePregnancies : List ( String, IndividualEncounterParticipant )
twoActivePregnancies =
    let
        old =
            pregnancyRegisteredDaysAgo 400
    in
    [ ( "earlier", { old | eddDate = Just (Date.add Date.Days 30 currentDate) } )
    , ( "today", pregnancyRegisteredDaysAgo 0 )
    , ( "child-visit", TestFixtures.testParticipant currentDate NutritionEncounter )
    ]


{-| One prenatal visit for the pregnancy with the given id, none for others.
-}
visitsFor : String -> IndividualEncounterParticipantId -> List ( PrenatalEncounterId, PrenatalEncounter )
visitsFor id sessionId =
    if fromEntityUuid sessionId == id then
        [ ( toEntityUuid "visit", visitStartedDaysAgo 30 NurseEncounter ) ]

    else
        []


resolveShownPregnancyTest : Test
resolveShownPregnancyTest =
    describe "resolveShownPregnancy"
        [ test "of two active pregnancies, the newest is shown, even with fewer visits" <|
            \_ ->
                shownPregnancyId (visitsFor "earlier") twoActivePregnancies
                    |> Expect.equal (Just "today")
        , test "an active pregnancy is shown over a newer concluded one" <|
            \_ ->
                let
                    concluded =
                        pregnancyConcludedDaysAgo 5
                in
                shownPregnancyId (always [])
                    [ ( "new-concluded", { concluded | startDate = Date.add Date.Days -30 currentDate } )
                    , ( "old-active", pregnancyRegisteredDaysAgo 300 )
                    ]
                    |> Expect.equal (Just "old-active")
        , test "of two active pregnancies registered the same day, the one with visits is shown" <|
            \_ ->
                shownPregnancyId (visitsFor "b") [ ( "a", pregnancyRegisteredDaysAgo 10 ), ( "b", pregnancyRegisteredDaysAgo 10 ) ]
                    |> Expect.equal (Just "b")
        , test "of two active pregnancies registered the same day, the choice does not depend on load order" <|
            \_ ->
                [ [ ( "b", pregnancyRegisteredDaysAgo 10 ), ( "a", pregnancyRegisteredDaysAgo 10 ) ]
                , [ ( "a", pregnancyRegisteredDaysAgo 10 ), ( "b", pregnancyRegisteredDaysAgo 10 ) ]
                ]
                    |> List.map (shownPregnancyId (always []))
                    |> Expect.equal [ Just "a", Just "a" ]
        , test "without an active pregnancy, one concluded in today's postpartum visit is kept" <|
            \_ ->
                let
                    encountersFor sessionId =
                        if fromEntityUuid sessionId == "concluded-today" then
                            [ ( toEntityUuid "visit", visitStartedDaysAgo 0 NursePostpartumEncounter ) ]

                        else
                            []
                in
                resolveShownPregnancy currentDate
                    False
                    encountersFor
                    (participants [ ( "concluded-earlier", pregnancyConcludedDaysAgo 30 ), ( "concluded-today", pregnancyConcludedDaysAgo 0 ) ])
                    |> Maybe.map (\shown -> ( fromEntityUuid shown.sessionId, shown.keptForPostpartumVisit ))
                    |> Expect.equal (Just ( "concluded-today", True ))
        ]



-- CHW VISIT BUTTONS
--
-- On the woman's Antenatal page a CHW sees three buttons: First Visit,
-- Subsequent Visit and Postpartum. Each one either opens an open visit
-- (`visitToResume`) or starts a new one. The input is the pregnancy's CHW
-- visits, newest first. Visit ids below name the visit, so a test can tell
-- which visit a button opens.
--
-- A CHW postpartum visit left open on an earlier day (tablet switched off
-- overnight, CHW moved to another patient before saving the outcome) must
-- still be reachable: Postpartum opens that same visit, and the two
-- antenatal buttons stay disabled. A postpartum visit opened today, or one
-- already ended, keeps today's behaviour, and so does an antenatal visit left
-- open on an earlier day.


{-| The CHW buttons for the given visits, newest first, keyed by visit id.
-}
chwButtons : List ( String, PrenatalEncounter ) -> ChwVisitButtons
chwButtons =
    List.map (Tuple.mapFirst toEntityUuid) >> resolveChwVisitButtons currentDate


{-| A visit started `startedDaysAgo` and ended `endedDaysAgo` days before
`currentDate`.
-}
visitStartedAndEndedDaysAgo : Int -> Int -> PrenatalEncounterType -> PrenatalEncounter
visitStartedAndEndedDaysAgo startedDaysAgo endedDaysAgo encounterType =
    let
        visit =
            visitStartedDaysAgo startedDaysAgo encounterType
    in
    { visit | endDate = Just (Date.add Date.Days -endedDaysAgo currentDate) }


{-| A completed first and second visit, older than the postpartum visit.
-}
earlierAntenatalVisits : List ( String, PrenatalEncounter )
earlierAntenatalVisits =
    [ ( "second", visitEndedDaysAgo 40 ChwSecondEncounter )
    , ( "first", visitEndedDaysAgo 80 ChwFirstEncounter )
    ]


{-| What Postpartum does: whether it is enabled, and which visit it opens
(`Nothing` means it starts a new visit).
-}
postpartumButton : ChwVisitButtons -> ( Bool, Maybe String )
postpartumButton buttons =
    ( buttons.postpartumVisitEnabled, Maybe.map fromEntityUuid buttons.visitToResume )


{-| Whether First Visit and Subsequent Visit are enabled.
-}
antenatalButtonsEnabled : ChwVisitButtons -> ( Bool, Bool )
antenatalButtonsEnabled buttons =
    ( buttons.firstVisitEnabled, buttons.subsequentVisitEnabled )


resolveChwVisitButtonsTest : Test
resolveChwVisitButtonsTest =
    let
        allDisabled =
            { visitToResume = Nothing
            , firstVisitEnabled = False
            , subsequentVisitType = ChwThirdPlusEncounter
            , subsequentVisitEnabled = False
            , postpartumVisitEnabled = False
            }
    in
    describe "resolveChwVisitButtons"
        [ -- Criterion 1: postpartum visit opened yesterday, never ended,
          -- after two completed antenatal visits.
          test "newest CHW visit is a postpartum visit started on an earlier day and not ended: the Postpartum button is enabled and opens that same visit; no new visit is created" <|
            \_ ->
                chwButtons (( "postpartum", visitStartedDaysAgo 1 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> postpartumButton
                    |> Expect.equal ( True, Just "postpartum" )

        -- Boundary: the visit was opened weeks ago, not just yesterday.
        , test "postpartum visit started 30 days ago and not ended: Postpartum opens that same visit" <|
            \_ ->
                chwButtons (( "postpartum", visitStartedDaysAgo 30 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> postpartumButton
                    |> Expect.equal ( True, Just "postpartum" )

        -- Boundary: the open postpartum visit follows an antenatal visit
        -- that was itself left open on an earlier day. Postpartum must open
        -- the postpartum visit, never the older antenatal one.
        , test "postpartum visit started on an earlier day and not ended, after an antenatal visit also left open: Postpartum opens the postpartum visit" <|
            \_ ->
                chwButtons
                    [ ( "postpartum", visitStartedDaysAgo 2 ChwPostpartumEncounter )
                    , ( "first", visitStartedDaysAgo 50 ChwFirstEncounter )
                    ]
                    |> postpartumButton
                    |> Expect.equal ( True, Just "postpartum" )

        -- Criterion 2: same scenario as criterion 1.
        , test "in that case the First Visit and Subsequent Visit buttons are disabled" <|
            \_ ->
                chwButtons (( "postpartum", visitStartedDaysAgo 1 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> antenatalButtonsEnabled
                    |> Expect.equal ( False, False )

        -- Criterion 3: no antenatal visit at all, only the open postpartum
        -- visit from an earlier day.
        , test "this holds when that postpartum visit is the woman's only visit: Postpartum opens it" <|
            \_ ->
                chwButtons [ ( "postpartum", visitStartedDaysAgo 1 ChwPostpartumEncounter ) ]
                    |> postpartumButton
                    |> Expect.equal ( True, Just "postpartum" )
        , test "this holds when that postpartum visit is the woman's only visit: First Visit and Subsequent Visit are disabled" <|
            \_ ->
                chwButtons [ ( "postpartum", visitStartedDaysAgo 1 ChwPostpartumEncounter ) ]
                    |> antenatalButtonsEnabled
                    |> Expect.equal ( False, False )

        -- Criterion 4 (unchanged): postpartum visit opened today, still open.
        , test "a postpartum visit started today and not ended: Postpartum opens it (unchanged)" <|
            \_ ->
                chwButtons (( "postpartum", visitStartedDaysAgo 0 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> Expect.equal
                        { visitToResume = Just (toEntityUuid "postpartum")
                        , firstVisitEnabled = False
                        , subsequentVisitType = ChwThirdPlusEncounter
                        , subsequentVisitEnabled = False
                        , postpartumVisitEnabled = True
                        }
        , test "a postpartum visit started today and not ended, as the only visit: Postpartum opens it (unchanged)" <|
            \_ ->
                chwButtons [ ( "postpartum", visitStartedDaysAgo 0 ChwPostpartumEncounter ) ]
                    |> postpartumButton
                    |> Expect.equal ( True, Just "postpartum" )

        -- Criterion 5 (unchanged): an ended postpartum visit leaves every
        -- button disabled, whichever day it started and ended.
        , test "a postpartum visit that was ended: Postpartum stays disabled (unchanged) - started and ended on an earlier day" <|
            \_ ->
                chwButtons (( "postpartum", visitEndedDaysAgo 3 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> Expect.equal allDisabled
        , test "a postpartum visit that was ended: Postpartum stays disabled (unchanged) - started on an earlier day, ended today" <|
            \_ ->
                chwButtons (( "postpartum", visitStartedAndEndedDaysAgo 3 0 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> Expect.equal allDisabled
        , test "a postpartum visit that was ended: Postpartum stays disabled (unchanged) - started and ended today" <|
            \_ ->
                chwButtons (( "postpartum", visitEndedDaysAgo 0 ChwPostpartumEncounter ) :: earlierAntenatalVisits)
                    |> Expect.equal allDisabled
        , test "a postpartum visit that was ended: Postpartum stays disabled (unchanged) - the only visit, ended on an earlier day" <|
            \_ ->
                chwButtons [ ( "postpartum", visitStartedAndEndedDaysAgo 5 2 ChwPostpartumEncounter ) ]
                    |> Expect.equal allDisabled

        -- Criterion 6 (unchanged): an antenatal CHW visit left open on an
        -- earlier day is not reopened. Subsequent Visit starts the next
        -- antenatal visit and Postpartum starts a new postpartum visit.
        , test "a first CHW visit left unfinished on an earlier day: the buttons behave as today" <|
            \_ ->
                chwButtons [ ( "first", visitStartedDaysAgo 3 ChwFirstEncounter ) ]
                    |> Expect.equal
                        { visitToResume = Nothing
                        , firstVisitEnabled = False
                        , subsequentVisitType = ChwSecondEncounter
                        , subsequentVisitEnabled = True
                        , postpartumVisitEnabled = True
                        }
        , test "a second CHW visit left unfinished on an earlier day: the buttons behave as today" <|
            \_ ->
                chwButtons
                    [ ( "second", visitStartedDaysAgo 3 ChwSecondEncounter )
                    , ( "first", visitEndedDaysAgo 40 ChwFirstEncounter )
                    ]
                    |> Expect.equal
                        { visitToResume = Nothing
                        , firstVisitEnabled = False
                        , subsequentVisitType = ChwThirdPlusEncounter
                        , subsequentVisitEnabled = True
                        , postpartumVisitEnabled = True
                        }
        , test "a third CHW visit left unfinished on an earlier day: the buttons behave as today" <|
            \_ ->
                chwButtons (( "third", visitStartedDaysAgo 3 ChwThirdPlusEncounter ) :: earlierAntenatalVisits)
                    |> Expect.equal
                        { visitToResume = Nothing
                        , firstVisitEnabled = False
                        , subsequentVisitType = ChwThirdPlusEncounter
                        , subsequentVisitEnabled = True
                        , postpartumVisitEnabled = True
                        }

        -- Boundary (unchanged): no CHW visit yet. First Visit and Postpartum
        -- start a new visit; Subsequent Visit is disabled.
        , test "no CHW visit yet: First Visit and Postpartum start a new visit (unchanged)" <|
            \_ ->
                chwButtons []
                    |> Expect.equal
                        { visitToResume = Nothing
                        , firstVisitEnabled = True
                        , subsequentVisitType = ChwThirdPlusEncounter
                        , subsequentVisitEnabled = False
                        , postpartumVisitEnabled = True
                        }
        ]



-- NURSE VISIT BUTTONS
--
-- On the woman's Antenatal page a nurse sees three buttons: First visit,
-- Subsequent visit and Postpartum. First visit and Subsequent visit open
-- `visitToResume` when there is one; Postpartum opens
-- `postpartumVisitToResume`, or starts a new postpartum visit when that is
-- `Nothing`. The input is the pregnancy's nurse visits, newest first. Visit
-- ids below name the visit, so a test can tell which visit a button opens.
--
-- The defect: while an antenatal visit is still open (today, or left open on
-- an earlier day), Postpartum starts a second visit beside it. Once that
-- postpartum visit exists the antenatal buttons are disabled, and the open
-- antenatal visit can never be reached again. The expected behaviour follows
-- the CHW page: while a visit is open, only that visit can be opened.
--
-- Whether a visit was ended today is carried in the visit's end date, so a
-- visit started on an earlier day and ended today is covered separately from
-- one started and ended today.


{-| The nurse buttons for the given visits, newest first, keyed by visit id.
-}
nurseButtons : List ( String, PrenatalEncounter ) -> NurseVisitButtons
nurseButtons =
    List.map (Tuple.mapFirst toEntityUuid) >> resolveNurseVisitButtons currentDate


{-| What nurse Postpartum does: whether it is enabled, and which visit it opens
(`Nothing` means it starts a new postpartum visit).
-}
nursePostpartumButton : NurseVisitButtons -> ( Bool, Maybe String )
nursePostpartumButton buttons =
    ( buttons.postpartumVisitEnabled, Maybe.map fromEntityUuid buttons.postpartumVisitToResume )


{-| Whether First visit is enabled, and which visit it opens.
-}
nurseFirstVisitButton : NurseVisitButtons -> ( Bool, Maybe String )
nurseFirstVisitButton buttons =
    ( buttons.firstVisitEnabled, Maybe.map fromEntityUuid buttons.visitToResume )


{-| Whether Subsequent visit is enabled, and which visit it opens.
-}
nurseSubsequentVisitButton : NurseVisitButtons -> ( Bool, Maybe String )
nurseSubsequentVisitButton buttons =
    ( buttons.subsequentVisitEnabled, Maybe.map fromEntityUuid buttons.visitToResume )


{-| Postpartum, then whether First visit and Subsequent visit are enabled.
-}
nursePostpartumAndAntenatalButtons : NurseVisitButtons -> ( ( Bool, Maybe String ), ( Bool, Bool ) )
nursePostpartumAndAntenatalButtons buttons =
    ( nursePostpartumButton buttons, ( buttons.firstVisitEnabled, buttons.subsequentVisitEnabled ) )


{-| Two completed nurse antenatal visits, older than any visit put before them.
-}
earlierNurseVisits : List ( String, PrenatalEncounter )
earlierNurseVisits =
    [ ( "second", visitEndedDaysAgo 40 NurseEncounter )
    , ( "first", visitEndedDaysAgo 80 NurseEncounter )
    ]


{-| What goes wrong when Postpartum is tapped for these visits, if anything:
a new postpartum visit started while another visit is open, or a visit
reopened that is not an open postpartum visit of this pregnancy.
-}
postpartumTapProblems : List ( String, PrenatalEncounter ) -> List String
postpartumTapProblems visits =
    let
        buttons =
            nurseButtons visits
    in
    if not buttons.postpartumVisitEnabled then
        []

    else
        let
            openVisits =
                List.filter (\( _, visit ) -> visit.endDate == Nothing) visits

            shape =
                "[" ++ String.join ", " (List.map Tuple.first visits) ++ "]"
        in
        case Maybe.map fromEntityUuid buttons.postpartumVisitToResume of
            Nothing ->
                if List.isEmpty openVisits then
                    []

                else
                    [ shape ++ ": Postpartum starts a new visit while " ++ String.join ", " (List.map Tuple.first openVisits) ++ " is open" ]

            Just resumedId ->
                if List.any (\( id, visit ) -> id == resumedId && visit.encounterType == NursePostpartumEncounter) openVisits then
                    []

                else
                    [ shape ++ ": Postpartum opens " ++ resumedId ++ ", which is not an open postpartum visit" ]


{-| Every one or two visit history in which only the newest visit may be open.
The ids describe the visit, so a failure names the shape that broke.
-}
nurseVisitHistories : List (List ( String, PrenatalEncounter ))
nurseVisitHistories =
    let
        visitTypes =
            [ ( "antenatal", NurseEncounter ), ( "postpartum", NursePostpartumEncounter ) ]

        newestStates =
            [ ( "open since today", visitStartedDaysAgo 0 )
            , ( "open since 3 days ago", visitStartedDaysAgo 3 )
            , ( "started and ended today", visitEndedDaysAgo 0 )
            , ( "started 3 days ago, ended today", visitStartedAndEndedDaysAgo 3 0 )
            , ( "ended 3 days ago", visitEndedDaysAgo 3 )
            ]

        olderStates =
            [ ( "ended 20 days ago", visitEndedDaysAgo 20 )
            , ( "started 20 days ago, ended today", visitStartedAndEndedDaysAgo 20 0 )
            ]

        visitsIn states =
            List.concatMap
                (\( typeLabel, encounterType ) ->
                    List.map (\( stateLabel, toVisit ) -> ( typeLabel ++ " " ++ stateLabel, toVisit encounterType )) states
                )
                visitTypes

        newest =
            visitsIn newestStates
    in
    List.map List.singleton newest
        ++ List.concatMap (\newer -> List.map (\older -> [ newer, older ]) (visitsIn olderStates)) newest


resolveNurseVisitButtonsTest : Test
resolveNurseVisitButtonsTest =
    describe "resolveNurseVisitButtons"
        [ -- Criterion 1: an open antenatal visit disables Postpartum, whether
          -- it was started today or on an earlier day, and whatever came
          -- before it.
          test "While an antenatal visit is open (started today or on an earlier day, not ended), the nurse's Postpartum button is disabled - the only visit, started today" <|
            \_ ->
                nurseButtons [ ( "antenatal", visitStartedDaysAgo 0 NurseEncounter ) ]
                    |> .postpartumVisitEnabled
                    |> Expect.equal False
        , test "While an antenatal visit is open (started today or on an earlier day, not ended), the nurse's Postpartum button is disabled - the only visit, started on an earlier day" <|
            \_ ->
                nurseButtons [ ( "antenatal", visitStartedDaysAgo 3 NurseEncounter ) ]
                    |> .postpartumVisitEnabled
                    |> Expect.equal False
        , test "While an antenatal visit is open (started today or on an earlier day, not ended), the nurse's Postpartum button is disabled - after completed visits, started today" <|
            \_ ->
                nurseButtons (( "antenatal", visitStartedDaysAgo 0 NurseEncounter ) :: earlierNurseVisits)
                    |> .postpartumVisitEnabled
                    |> Expect.equal False
        , test "While an antenatal visit is open (started today or on an earlier day, not ended), the nurse's Postpartum button is disabled - after completed visits, started 30 days ago" <|
            \_ ->
                nurseButtons (( "antenatal", visitStartedDaysAgo 30 NurseEncounter ) :: earlierNurseVisits)
                    |> .postpartumVisitEnabled
                    |> Expect.equal False

        -- Boundary: an earlier postpartum visit, already ended, is not a
        -- reason to let Postpartum start a second visit beside the open
        -- antenatal one.
        , test "While an antenatal visit is open, Postpartum is disabled - after an ended postpartum visit" <|
            \_ ->
                nurseButtons
                    (( "antenatal", visitStartedDaysAgo 2 NurseEncounter )
                        :: ( "earlier-postpartum", visitEndedDaysAgo 20 NursePostpartumEncounter )
                        :: earlierNurseVisits
                    )
                    |> .postpartumVisitEnabled
                    |> Expect.equal False

        -- Boundary: an older visit ended today does not change that the
        -- newest antenatal visit is open.
        , test "While an antenatal visit is open, Postpartum is disabled - an older visit was ended today" <|
            \_ ->
                nurseButtons
                    [ ( "antenatal", visitStartedDaysAgo 0 NurseEncounter )
                    , ( "first", visitStartedAndEndedDaysAgo 5 0 NurseEncounter )
                    ]
                    |> .postpartumVisitEnabled
                    |> Expect.equal False

        -- Criterion 2: the open antenatal visit stays reachable. As the only
        -- visit it is the first visit; after other visits it is a
        -- subsequent one.
        , test "In that state the open antenatal visit can still be reached: First visit opens it when it is the pregnancy's only visit - started today" <|
            \_ ->
                nurseButtons [ ( "antenatal", visitStartedDaysAgo 0 NurseEncounter ) ]
                    |> nurseFirstVisitButton
                    |> Expect.equal ( True, Just "antenatal" )
        , test "In that state the open antenatal visit can still be reached: First visit opens it when it is the pregnancy's only visit - started on an earlier day" <|
            \_ ->
                nurseButtons [ ( "antenatal", visitStartedDaysAgo 3 NurseEncounter ) ]
                    |> nurseFirstVisitButton
                    |> Expect.equal ( True, Just "antenatal" )
        , test "In that state the open antenatal visit can still be reached: Subsequent visit opens it otherwise - started today" <|
            \_ ->
                nurseButtons (( "antenatal", visitStartedDaysAgo 0 NurseEncounter ) :: earlierNurseVisits)
                    |> nurseSubsequentVisitButton
                    |> Expect.equal ( True, Just "antenatal" )
        , test "In that state the open antenatal visit can still be reached: Subsequent visit opens it otherwise - started 30 days ago" <|
            \_ ->
                nurseButtons (( "antenatal", visitStartedDaysAgo 30 NurseEncounter ) :: earlierNurseVisits)
                    |> nurseSubsequentVisitButton
                    |> Expect.equal ( True, Just "antenatal" )
        , test "In that state the open antenatal visit can still be reached: Subsequent visit opens it otherwise - after a single ended postpartum visit" <|
            \_ ->
                nurseButtons
                    [ ( "antenatal", visitStartedDaysAgo 2 NurseEncounter )
                    , ( "earlier-postpartum", visitEndedDaysAgo 20 NursePostpartumEncounter )
                    ]
                    |> nurseSubsequentVisitButton
                    |> Expect.equal ( True, Just "antenatal" )
        , test "In that state the open antenatal visit can still be reached: Subsequent visit opens it otherwise - an older visit was ended today" <|
            \_ ->
                nurseButtons
                    [ ( "antenatal", visitStartedDaysAgo 0 NurseEncounter )
                    , ( "first", visitStartedAndEndedDaysAgo 5 0 NurseEncounter )
                    ]
                    |> nurseSubsequentVisitButton
                    |> Expect.equal ( True, Just "antenatal" )

        -- Criterion 3: an open postpartum visit is reopened by Postpartum,
        -- and both antenatal buttons are disabled.
        , test "While a postpartum visit is open, Postpartum is enabled and opens that visit; First visit and Subsequent visit are disabled - the only visit, started today" <|
            \_ ->
                nurseButtons [ ( "postpartum", visitStartedDaysAgo 0 NursePostpartumEncounter ) ]
                    |> nursePostpartumAndAntenatalButtons
                    |> Expect.equal ( ( True, Just "postpartum" ), ( False, False ) )
        , test "While a postpartum visit is open, Postpartum is enabled and opens that visit; First visit and Subsequent visit are disabled - the only visit, started on an earlier day" <|
            \_ ->
                nurseButtons [ ( "postpartum", visitStartedDaysAgo 3 NursePostpartumEncounter ) ]
                    |> nursePostpartumAndAntenatalButtons
                    |> Expect.equal ( ( True, Just "postpartum" ), ( False, False ) )
        , test "While a postpartum visit is open, Postpartum is enabled and opens that visit; First visit and Subsequent visit are disabled - after completed visits, started today" <|
            \_ ->
                nurseButtons (( "postpartum", visitStartedDaysAgo 0 NursePostpartumEncounter ) :: earlierNurseVisits)
                    |> nursePostpartumAndAntenatalButtons
                    |> Expect.equal ( ( True, Just "postpartum" ), ( False, False ) )
        , test "While a postpartum visit is open, Postpartum is enabled and opens that visit; First visit and Subsequent visit are disabled - after completed visits, started 30 days ago" <|
            \_ ->
                nurseButtons (( "postpartum", visitStartedDaysAgo 30 NursePostpartumEncounter ) :: earlierNurseVisits)
                    |> nursePostpartumAndAntenatalButtons
                    |> Expect.equal ( ( True, Just "postpartum" ), ( False, False ) )

        -- Boundary: an antenatal visit ended today does not stop Postpartum
        -- reopening the postpartum visit that is open after it.
        , test "While a postpartum visit is open, Postpartum opens it - an older antenatal visit was ended today" <|
            \_ ->
                nurseButtons
                    [ ( "postpartum", visitStartedDaysAgo 0 NursePostpartumEncounter )
                    , ( "second", visitStartedAndEndedDaysAgo 3 0 NurseEncounter )
                    ]
                    |> nursePostpartumAndAntenatalButtons
                    |> Expect.equal ( ( True, Just "postpartum" ), ( False, False ) )

        -- Criterion 4: no open visit. Postpartum starts a new visit unless
        -- the last visit was a postpartum one or a visit was ended today.
        , test "With no open visit, Postpartum is enabled - the last visit was an antenatal visit ended yesterday" <|
            \_ ->
                nurseButtons (( "third", visitEndedDaysAgo 1 NurseEncounter ) :: earlierNurseVisits)
                    |> nursePostpartumButton
                    |> Expect.equal ( True, Nothing )
        , test "With no open visit, Postpartum is enabled - the last visit was an antenatal visit started 10 days ago and ended 3 days ago" <|
            \_ ->
                nurseButtons (( "third", visitStartedAndEndedDaysAgo 10 3 NurseEncounter ) :: earlierNurseVisits)
                    |> nursePostpartumButton
                    |> Expect.equal ( True, Nothing )
        , test "With no open visit, Postpartum is enabled - the only visit was an antenatal visit ended on an earlier day" <|
            \_ ->
                nurseButtons [ ( "first", visitEndedDaysAgo 3 NurseEncounter ) ]
                    |> nursePostpartumButton
                    |> Expect.equal ( True, Nothing )
        , test "With no open visit, Postpartum is enabled unless the last visit was a postpartum visit - ended on an earlier day" <|
            \_ ->
                nurseButtons (( "postpartum", visitEndedDaysAgo 3 NursePostpartumEncounter ) :: earlierNurseVisits)
                    |> nursePostpartumButton
                    |> Expect.equal ( False, Nothing )
        , test "With no open visit, Postpartum is enabled unless the last visit was a postpartum visit - the only visit, ended on an earlier day" <|
            \_ ->
                nurseButtons [ ( "postpartum", visitStartedAndEndedDaysAgo 5 2 NursePostpartumEncounter ) ]
                    |> nursePostpartumButton
                    |> Expect.equal ( False, Nothing )
        , test "With no open visit, Postpartum is enabled unless a visit was ended today - an antenatal visit started and ended today" <|
            \_ ->
                nurseButtons (( "third", visitEndedDaysAgo 0 NurseEncounter ) :: earlierNurseVisits)
                    |> .postpartumVisitEnabled
                    |> Expect.equal False
        , test "With no open visit, Postpartum is enabled unless the last visit started and ended today - an antenatal visit started on an earlier day and ended today does not block it" <|
            \_ ->
                nurseButtons (( "third", visitStartedAndEndedDaysAgo 3 0 NurseEncounter ) :: earlierNurseVisits)
                    |> .postpartumVisitEnabled
                    |> Expect.equal True
        , test "With no open visit, Postpartum is enabled unless a visit was ended today - a postpartum visit started on an earlier day and ended today" <|
            \_ ->
                nurseButtons (( "postpartum", visitStartedAndEndedDaysAgo 3 0 NursePostpartumEncounter ) :: earlierNurseVisits)
                    |> .postpartumVisitEnabled
                    |> Expect.equal False

        -- Criterion 5: no nurse visit yet.
        , test "With no visits at all, Postpartum and First visit are enabled and Subsequent visit is disabled" <|
            \_ ->
                nurseButtons []
                    |> Expect.equal
                        { visitToResume = Nothing
                        , firstVisitEnabled = True
                        , subsequentVisitEnabled = False
                        , postpartumVisitEnabled = True
                        , postpartumVisitToResume = Nothing
                        }

        -- Criterion 6: over every one or two visit history in which only the
        -- newest visit may be open, Postpartum either is disabled, reopens an
        -- open postpartum visit, or starts a new visit when none is open.
        , test "Tapping Postpartum never leaves the pregnancy with two open visits" <|
            \_ ->
                List.concatMap postpartumTapProblems nurseVisitHistories
                    |> Expect.equal []
        ]



-- VITALS RECHECK
--
-- At a nurse antenatal visit, a borderline blood pressure (systolic 140-159
-- or diastolic 90-109) is measured again two hours later. While the recheck
-- is pending the Next Steps activity shows the Wait task, and the recheck
-- itself is the Vitals task of the recurrent phase. A repeated reading still
-- at 140 / 90 or above diagnoses hypertension: gestational from week 20,
-- chronic before it. A reading of 160 / 110 or above diagnoses hypertension
-- at once, with no recheck.
--
-- Hypertension and moderate preeclampsia are chronic for the rest of the
-- pregnancy, so once either was diagnosed at an earlier visit, there is
-- nothing for a recheck to decide: no recheck is scheduled, and no recheck
-- vitals task is shown. Postpartum visits never recheck.
--
-- The scheduling decision is `vitalsRecheckAllowed`: the vitals save handler
-- asks it whether to record the recheck as a pending test. The Wait task and
-- the recurrent Vitals task are read from what was saved, so they are tested
-- here from the saved shapes: a pending recheck test in the labs results
-- record, and the vitals measurement.
--
-- Every visit below happens on `currentDate`; earlier visits of the same
-- pregnancy are whole weeks before it.


{-| The LMP that puts a visit on `currentDate` at the given gestational age,
counted in days (140 days is exactly week 20).
-}
lmpForEGADays : Int -> NominalDate
lmpForEGADays days =
    Date.add Date.Days -days currentDate


{-| A nurse visit of the given type on `currentDate`, at the given
gestational age in days, after the given earlier nurse visits of the
pregnancy, holding the given measurements. Nothing is diagnosed at it yet.
-}
nurseVisit : PrenatalEncounterType -> Int -> List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
nurseVisit encounterType egaDays earlierVisits measurements =
    { id = toEntityUuid "visit"
    , encounter = emptyPrenatalEncounter (toEntityUuid "pregnancy") currentDate encounterType Nothing
    , participant = TestFixtures.testParticipant (lmpForEGADays egaDays) AntenatalEncounter
    , person = TestFixtures.testPerson
    , measurements = measurements
    , nursePreviousEncountersData = earlierVisits
    , chwPreviousMeasurementsWithDates = []
    , globalLmpDate = Just (lmpForEGADays egaDays)
    , globalObstetricHistory = Nothing
    , vaccinationHistory = AssocList.empty
    , vaccinationProgress = AssocList.empty
    }


{-| A nurse antenatal visit at 24 weeks: past week 20, so a hypertension
found here is gestational.
-}
antenatalVisit : List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
antenatalVisit =
    nurseVisit NurseEncounter (24 * 7)


{-| A nurse postpartum visit, two weeks after a term birth.
-}
postpartumVisit : List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
postpartumVisit =
    nurseVisit NursePostpartumEncounter (42 * 7)


{-| An earlier nurse antenatal visit of the pregnancy, `weeksAgo` weeks
before `currentDate`, where the given diagnoses were made. Its blood
pressure was normal.
-}
earlierVisit : Int -> List PrenatalDiagnosis -> PreviousEncounterData
earlierVisit weeksAgo diagnoses =
    { startDate = Date.add Date.Weeks -weeksAgo currentDate
    , diagnoses = EverySet.fromList diagnoses
    , pastDiagnoses = EverySet.empty
    , measurements = withBloodPressure 120 80 emptyPrenatalMeasurements
    }


{-| One earlier visit, four weeks back, with nothing diagnosed.
-}
oneUneventfulEarlierVisit : List PreviousEncounterData
oneUneventfulEarlierVisit =
    [ earlierVisit 4 [] ]


{-| The vitals measurement with the given first reading, systolic first, and
no repeated reading yet.
-}
withBloodPressure : Float -> Float -> PrenatalMeasurements -> PrenatalMeasurements
withBloodPressure sys dia measurements =
    { measurements | vitals = TestFixtures.wrapMeasurement currentDate (TestFixtures.vitalsValueWith sys dia) }


{-| The vitals measurement with a first reading and the repeated reading
taken two hours later, systolic first in each pair.
-}
withRecheckedBloodPressure : ( Float, Float ) -> ( Float, Float ) -> PrenatalMeasurements -> PrenatalMeasurements
withRecheckedBloodPressure ( sys, dia ) ( sysRepeated, diaRepeated ) measurements =
    let
        first =
            TestFixtures.vitalsValueWith sys dia
    in
    { measurements
        | vitals =
            TestFixtures.wrapMeasurement currentDate
                { first | sysRepeated = Just sysRepeated, diaRepeated = Just diaRepeated }
    }


{-| The labs results record with the given tests pending: ordered at this
visit, no result yet. A scheduled recheck is the pending `TestVitalsRecheck`.
-}
withPendingTests : List LaboratoryTest -> PrenatalMeasurements -> PrenatalMeasurements
withPendingTests tests measurements =
    { measurements | labsResults = TestFixtures.wrapMeasurement currentDate (TestFixtures.labsEntry currentDate tests []) }


{-| A borderline first reading, 150 / 95, as in the issue's example.
-}
borderlineReading : PrenatalMeasurements
borderlineReading =
    withBloodPressure 150 95 emptyPrenatalMeasurements


{-| The visit as the app holds it after the initial phase: the diagnoses
the visit's measurements give are stored on the encounter.
-}
withItsDiagnoses : AssembledData -> AssembledData
withItsDiagnoses assembled =
    let
        encounter =
            assembled.encounter
    in
    { assembled | encounter = { encounter | diagnoses = generatePrenatalDiagnosesForNurse assembled } }


{-| Whether the Wait task is one of the visit's Next Steps tasks.
-}
waitTaskShown : AssembledData -> Bool
waitTaskShown assembled =
    resolveNextStepsTasks currentDate assembled
        |> List.member NextStepsWait


{-| Whether the recurrent phase shows the recheck vitals task (a nurse, not
a lab technician).
-}
recheckVitalsTaskShown : AssembledData -> Bool
recheckVitalsTaskShown assembled =
    Pages.Prenatal.RecurrentActivity.Utils.expectActivity currentDate False assembled RecurrentExamination


{-| The hypertension diagnoses the visit's measurements give, in a fixed
order: chronic before gestational, immediate before after-recheck.
-}
hypertensionDiagnosed : AssembledData -> List PrenatalDiagnosis
hypertensionDiagnosed assembled =
    let
        diagnoses =
            generatePrenatalDiagnosesForNurse assembled
    in
    List.filter (\diagnosis -> EverySet.member diagnosis diagnoses) allHypertensionDiagnoses


allHypertensionDiagnoses : List PrenatalDiagnosis
allHypertensionDiagnoses =
    [ DiagnosisChronicHypertensionImmediate
    , DiagnosisChronicHypertensionAfterRecheck
    , DiagnosisGestationalHypertensionImmediate
    , DiagnosisGestationalHypertensionAfterRecheck
    ]


{-| Every stored form of moderate preeclampsia: both phases, before and from
week 37.
-}
allModeratePreeclampsiaDiagnoses : List PrenatalDiagnosis
allModeratePreeclampsiaDiagnoses =
    [ DiagnosisModeratePreeclampsiaInitialPhase
    , DiagnosisModeratePreeclampsiaInitialPhaseEGA37Plus
    , DiagnosisModeratePreeclampsiaRecurrentPhase
    , DiagnosisModeratePreeclampsiaRecurrentPhaseEGA37Plus
    ]


vitalsRecheckTest : Test
vitalsRecheckTest =
    describe "Vitals recheck at nurse visits"
        [ laterVisitWithoutEarlierHypertensionTest
        , laterVisitRecheckDiagnosesTest
        , firstVisitTest
        , earlierHypertensionTest
        , postpartumTest
        , severeReadingTest
        , normalReadingTest
        , scheduledRecheckTest
        ]


{-| A recheck saved before the rules changed, or before an earlier diagnosis
synced in, stays completable in the recurrent phase.
-}
scheduledRecheckTest : Test
scheduledRecheckTest =
    describe "A scheduled recheck keeps its vitals task"
        [ test "at a postpartum visit" <|
            \_ ->
                postpartumVisit [] (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> withItsDiagnoses
                    |> recheckVitalsTaskShown
                    |> Expect.equal True
        , test "after hypertension diagnosed at an earlier visit" <|
            \_ ->
                antenatalVisit [ earlierVisit 4 [ DiagnosisGestationalHypertensionImmediate ] ]
                    (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> withItsDiagnoses
                    |> recheckVitalsTaskShown
                    |> Expect.equal True
        , test "not when it was scheduled on an earlier day" <|
            \_ ->
                let
                    yesterday =
                        Date.add Date.Days -1 currentDate
                in
                { borderlineReading | labsResults = TestFixtures.wrapMeasurement yesterday (TestFixtures.labsEntry yesterday [ TestVitalsRecheck ] []) }
                    |> antenatalVisit []
                    |> withItsDiagnoses
                    |> recheckVitalsTaskShown
                    |> Expect.equal False
        , test "not when only another test is pending" <|
            \_ ->
                antenatalVisit [] (withPendingTests [ TestHemoglobin ] borderlineReading)
                    |> withItsDiagnoses
                    |> recheckVitalsTaskShown
                    |> Expect.equal False
        ]


laterVisitWithoutEarlierHypertensionTest : Test
laterVisitWithoutEarlierHypertensionTest =
    describe "At a nurse antenatal visit after the first, with no hypertension or moderate preeclampsia diagnosed earlier in the pregnancy, a borderline reading schedules the two-hour recheck, and the Wait task appears"
        [ test "a borderline reading schedules the two-hour recheck" <|
            \_ ->
                antenatalVisit oneUneventfulEarlierVisit borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal True

        -- The third visit: two earlier visits, neither diagnosing hypertension.
        , test "after two earlier visits, a borderline reading schedules the two-hour recheck" <|
            \_ ->
                antenatalVisit [ earlierVisit 4 [], earlierVisit 8 [] ] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal True

        -- What was diagnosed earlier is unrelated to blood pressure.
        , test "after an earlier visit that diagnosed only malaria and heartburn, a borderline reading schedules the two-hour recheck" <|
            \_ ->
                antenatalVisit [ earlierVisit 4 [ DiagnosisHeartburn, DiagnosisMalariaInitialPhase ] ] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal True

        -- Before week 20 the recheck still decides, as chronic hypertension.
        , test "at a later visit at 16 weeks, a borderline reading schedules the two-hour recheck" <|
            \_ ->
                nurseVisit NurseEncounter (16 * 7) oneUneventfulEarlierVisit borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal True

        -- Once the recheck is recorded as a pending test, Next Steps waits for it.
        , test "the Wait task appears while the scheduled recheck is pending" <|
            \_ ->
                antenatalVisit oneUneventfulEarlierVisit (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> waitTaskShown
                    |> Expect.equal True

        -- The recheck itself, in the recurrent phase, for each borderline shape:
        -- both numbers, systolic only, diastolic only.
        , test "the recurrent phase shows the recheck vitals task for 150 / 95, 150 / 80 and 130 / 95" <|
            \_ ->
                [ ( 150, 95 ), ( 150, 80 ), ( 130, 95 ) ]
                    |> List.map
                        (\( sys, dia ) ->
                            withBloodPressure sys dia emptyPrenatalMeasurements
                                |> withPendingTests [ TestVitalsRecheck ]
                                |> antenatalVisit oneUneventfulEarlierVisit
                                |> withItsDiagnoses
                                |> recheckVitalsTaskShown
                        )
                    |> Expect.equal [ True, True, True ]
        ]


laterVisitRecheckDiagnosesTest : Test
laterVisitRecheckDiagnosesTest =
    let
        recheckedAt egaDays first repeated =
            emptyPrenatalMeasurements
                |> withRecheckedBloodPressure first repeated
                |> nurseVisit NurseEncounter egaDays oneUneventfulEarlierVisit
                |> hypertensionDiagnosed
    in
    describe "At such a visit, a repeated reading that is still 140 / 90 or above diagnoses hypertension, gestational from week 20 and chronic before it, as at the first visit"
        [ test "repeated 150 / 95 at 24 weeks diagnoses gestational hypertension after recheck" <|
            \_ ->
                recheckedAt (24 * 7) ( 150, 95 ) ( 150, 95 )
                    |> Expect.equal [ DiagnosisGestationalHypertensionAfterRecheck ]
        , test "repeated 150 / 95 at 16 weeks diagnoses chronic hypertension after recheck" <|
            \_ ->
                recheckedAt (16 * 7) ( 150, 95 ) ( 150, 95 )
                    |> Expect.equal [ DiagnosisChronicHypertensionAfterRecheck ]
        , test "repeated 150 / 95 at exactly 20 weeks is gestational" <|
            \_ ->
                recheckedAt 140 ( 150, 95 ) ( 150, 95 )
                    |> Expect.equal [ DiagnosisGestationalHypertensionAfterRecheck ]
        , test "repeated 150 / 95 at 19 weeks and 6 days is chronic" <|
            \_ ->
                recheckedAt 139 ( 150, 95 ) ( 150, 95 )
                    |> Expect.equal [ DiagnosisChronicHypertensionAfterRecheck ]
        , test "repeated 140 / 80 (systolic at the threshold) diagnoses hypertension" <|
            \_ ->
                recheckedAt (24 * 7) ( 150, 95 ) ( 140, 80 )
                    |> Expect.equal [ DiagnosisGestationalHypertensionAfterRecheck ]
        , test "repeated 130 / 90 (diastolic at the threshold) diagnoses hypertension" <|
            \_ ->
                recheckedAt (24 * 7) ( 150, 95 ) ( 130, 90 )
                    |> Expect.equal [ DiagnosisGestationalHypertensionAfterRecheck ]
        , test "repeated 139 / 89 diagnoses no hypertension" <|
            \_ ->
                recheckedAt (24 * 7) ( 150, 95 ) ( 139, 89 )
                    |> Expect.equal []
        ]


firstVisitTest : Test
firstVisitTest =
    describe "At the first nurse visit, the recheck works as it does today"
        [ test "a borderline reading schedules the two-hour recheck" <|
            \_ ->
                antenatalVisit [] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal True

        -- CHW visits came first; this is still the first nurse visit.
        , test "after CHW visits only, a borderline reading schedules the two-hour recheck" <|
            \_ ->
                let
                    assembled =
                        antenatalVisit [] borderlineReading
                in
                { assembled
                    | chwPreviousMeasurementsWithDates =
                        [ ( Date.add Date.Weeks -4 currentDate, ChwFirstEncounter, emptyPrenatalMeasurements ) ]
                }
                    |> vitalsRecheckAllowed
                    |> Expect.equal True
        , test "the Wait task appears while the scheduled recheck is pending" <|
            \_ ->
                antenatalVisit [] (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> waitTaskShown
                    |> Expect.equal True
        , test "the recurrent phase shows the recheck vitals task" <|
            \_ ->
                antenatalVisit [] (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> withItsDiagnoses
                    |> recheckVitalsTaskShown
                    |> Expect.equal True
        , test "repeated 150 / 95 at 24 weeks diagnoses gestational hypertension after recheck" <|
            \_ ->
                emptyPrenatalMeasurements
                    |> withRecheckedBloodPressure ( 150, 95 ) ( 150, 95 )
                    |> antenatalVisit []
                    |> hypertensionDiagnosed
                    |> Expect.equal [ DiagnosisGestationalHypertensionAfterRecheck ]
        ]


earlierHypertensionTest : Test
earlierHypertensionTest =
    let
        diagnosedEarlier =
            allHypertensionDiagnoses ++ allModeratePreeclampsiaDiagnoses

        -- For each diagnosis made at the earlier visit, the answer at this one.
        forEachEarlierDiagnosis check =
            List.map (\diagnosis -> ( diagnosis, check [ earlierVisit 4 [ diagnosis ] ] )) diagnosedEarlier

        allFalse =
            List.map (\diagnosis -> ( diagnosis, False )) diagnosedEarlier
    in
    describe "When hypertension or moderate preeclampsia was diagnosed at an earlier visit of the pregnancy, a borderline reading schedules no recheck and shows no Wait task. The recheck vitals task does not appear even when another test opens the recurrent phase"
        [ test "a borderline reading schedules no recheck" <|
            \_ ->
                forEachEarlierDiagnosis (\earlier -> vitalsRecheckAllowed (antenatalVisit earlier borderlineReading))
                    |> Expect.equal allFalse

        -- Diagnosed two visits back, with an uneventful visit in between.
        , test "diagnosed at a visit before the latest one, a borderline reading schedules no recheck" <|
            \_ ->
                antenatalVisit [ earlierVisit 4 [], earlierVisit 8 [ DiagnosisModeratePreeclampsiaInitialPhase ] ] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal False

        -- Nothing was scheduled, so no test is pending.
        , test "no Wait task is shown" <|
            \_ ->
                forEachEarlierDiagnosis (\earlier -> waitTaskShown (antenatalVisit earlier borderlineReading))
                    |> Expect.equal allFalse

        -- A pending hemoglobin result opens the recurrent phase on its own.
        , test "the recheck vitals task does not appear when a pending hemoglobin test opens the recurrent phase" <|
            \_ ->
                forEachEarlierDiagnosis
                    (\earlier ->
                        antenatalVisit earlier (withPendingTests [ TestHemoglobin ] borderlineReading)
                            |> withItsDiagnoses
                            |> recheckVitalsTaskShown
                    )
                    |> Expect.equal allFalse
        ]


postpartumTest : Test
postpartumTest =
    describe "At a postpartum visit, a borderline reading never schedules a recheck, even when it is the woman's first nurse visit"
        [ test "at the woman's first nurse visit, a borderline reading schedules no recheck" <|
            \_ ->
                postpartumVisit [] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal False
        , test "after antenatal visits with no hypertension, a borderline reading schedules no recheck" <|
            \_ ->
                postpartumVisit [ earlierVisit 6 [], earlierVisit 20 [] ] borderlineReading
                    |> vitalsRecheckAllowed
                    |> Expect.equal False

        -- Even a pending recheck saved by an older version shows no Wait task.
        , test "no Wait task is shown, even with a pending recheck test" <|
            \_ ->
                postpartumVisit [] (withPendingTests [ TestVitalsRecheck ] borderlineReading)
                    |> waitTaskShown
                    |> Expect.equal False
        ]


severeReadingTest : Test
severeReadingTest =
    let
        -- The reading at a visit at the given gestational age, after the
        -- given earlier visits: its hypertension diagnoses, and whether the
        -- recurrent phase shows the recheck vitals task once the visit's
        -- diagnoses are stored.
        readingAt egaDays earlier ( sys, dia ) =
            let
                assembled =
                    nurseVisit NurseEncounter egaDays earlier (withBloodPressure sys dia emptyPrenatalMeasurements)
            in
            ( hypertensionDiagnosed assembled
            , recheckVitalsTaskShown (withItsDiagnoses assembled)
            )

        immediately diagnosis =
            ( [ diagnosis ], False )
    in
    describe "A reading of 160 / 110 or above at any visit diagnoses without a recheck, as today"
        [ test "170 / 85 at a later visit at 24 weeks diagnoses gestational hypertension at once" <|
            \_ ->
                readingAt (24 * 7) oneUneventfulEarlierVisit ( 170, 85 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)
        , test "130 / 112 at a later visit at 24 weeks diagnoses gestational hypertension at once" <|
            \_ ->
                readingAt (24 * 7) oneUneventfulEarlierVisit ( 130, 112 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)
        , test "160 / 80 (systolic at the threshold) at a later visit diagnoses at once" <|
            \_ ->
                readingAt (24 * 7) oneUneventfulEarlierVisit ( 160, 80 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)
        , test "130 / 110 (diastolic at the threshold) at a later visit diagnoses at once" <|
            \_ ->
                readingAt (24 * 7) oneUneventfulEarlierVisit ( 130, 110 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)

        -- One number severe, the other borderline: still no recheck.
        , test "165 / 95 at a later visit diagnoses at once, with no recheck vitals task" <|
            \_ ->
                readingAt (24 * 7) oneUneventfulEarlierVisit ( 165, 95 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)
        , test "170 / 85 at a later visit at 16 weeks diagnoses chronic hypertension at once" <|
            \_ ->
                readingAt (16 * 7) oneUneventfulEarlierVisit ( 170, 85 )
                    |> Expect.equal (immediately DiagnosisChronicHypertensionImmediate)
        , test "170 / 85 at the first visit at 24 weeks diagnoses gestational hypertension at once" <|
            \_ ->
                readingAt (24 * 7) [] ( 170, 85 )
                    |> Expect.equal (immediately DiagnosisGestationalHypertensionImmediate)
        ]


normalReadingTest : Test
normalReadingTest =
    let
        -- The normal reading at a visit after the given earlier visits: its
        -- hypertension diagnoses, whether the Wait task is shown, and
        -- whether the recurrent phase shows the recheck vitals task.
        readingAfter earlier ( sys, dia ) =
            let
                assembled =
                    antenatalVisit earlier (withBloodPressure sys dia emptyPrenatalMeasurements)
            in
            ( hypertensionDiagnosed assembled
            , waitTaskShown assembled
            , recheckVitalsTaskShown (withItsDiagnoses assembled)
            )

        nothing =
            ( [], False, False )
    in
    describe "A normal reading schedules no recheck at any visit"
        [ test "120 / 80 at the first visit: no diagnosis, no Wait task, no recheck vitals task" <|
            \_ ->
                readingAfter [] ( 120, 80 )
                    |> Expect.equal nothing
        , test "120 / 80 at a later visit: no diagnosis, no Wait task, no recheck vitals task" <|
            \_ ->
                readingAfter oneUneventfulEarlierVisit ( 120, 80 )
                    |> Expect.equal nothing

        -- Just under both borderline thresholds.
        , test "139 / 89 at a later visit: no diagnosis, no Wait task, no recheck vitals task" <|
            \_ ->
                readingAfter oneUneventfulEarlierVisit ( 139, 89 )
                    |> Expect.equal nothing
        ]



-- Alerts that depend on the week of pregnancy at the time of the obstetrical
-- exam. "No fetal movement" and a fetal heart rate of 0 are normal before
-- week 20; a breech or transverse presentation is normal before week 32.
-- Each alert is judged at the week the exam was done, never at the week the
-- visit or the report happens to be opened on.
--
-- Every pregnancy below has the same LMP, so a date names its week: `onWeek 18`
-- is the first day of week 18. Each exam is stored with the date of the visit
-- that recorded it, both on the measurement and as that visit's start date.
-- The "opened on" date is the date the page is looked at; a visit reopened
-- later keeps its own start date.


examLmp : NominalDate
examLmp =
    Date.fromCalendarDate 2026 Time.Jan 5


{-| The given day of the given week of pregnancy.
-}
onWeekAndDay : Int -> Int -> NominalDate
onWeekAndDay weeks days =
    Date.add Date.Days (weeks * 7 + days) examLmp


{-| The first day of the given week of pregnancy.
-}
onWeek : Int -> NominalDate
onWeek weeks =
    onWeekAndDay weeks 0


{-| An exam finding nothing abnormal: head-down baby, moving, heart rate 140.
-}
normalExam : ObstetricalExamValue
normalExam =
    { fundalPalpable = True
    , fundalHeight = Just (HeightInCm 25)
    , fetalPresentation = Cephalic
    , fetalMovement = True
    , fetalHeartRate = 140
    , cSectionScar = NoScar
    }


noFetalMovement : ObstetricalExamValue
noFetalMovement =
    { normalExam | fetalMovement = False }


fetalHeartRateZero : ObstetricalExamValue
fetalHeartRateZero =
    { normalExam | fetalHeartRate = 0 }


withPresentation : FetalPresentation -> ObstetricalExamValue
withPresentation presentation =
    { normalExam | fetalPresentation = presentation }


{-| Measurements holding only the given obstetrical exam, taken on the date.
-}
examOn : NominalDate -> ObstetricalExamValue -> PrenatalMeasurements
examOn date value =
    { emptyPrenatalMeasurements | obstetricalExam = TestFixtures.wrapMeasurement date value }


{-| An earlier nurse visit on the given date, holding the given exam.
-}
earlierNurseExam : NominalDate -> ObstetricalExamValue -> PreviousEncounterData
earlierNurseExam date value =
    { startDate = date
    , diagnoses = EverySet.empty
    , pastDiagnoses = EverySet.empty
    , measurements = examOn date value
    }


{-| A visit of the given type, started on the given date, still open, after
the given earlier nurse visits (oldest first), holding the given measurements.
-}
pregnancyVisit : PrenatalEncounterType -> NominalDate -> List PreviousEncounterData -> PrenatalMeasurements -> AssembledData
pregnancyVisit encounterType startDate earlierVisits measurements =
    { id = toEntityUuid "visit"
    , encounter = emptyPrenatalEncounter (toEntityUuid "pregnancy") startDate encounterType Nothing
    , participant = TestFixtures.testParticipant examLmp AntenatalEncounter
    , person = TestFixtures.testPerson
    , measurements = measurements
    , nursePreviousEncountersData = earlierVisits
    , chwPreviousMeasurementsWithDates = []
    , globalLmpDate = Just examLmp
    , globalObstetricHistory = Nothing
    , vaccinationHistory = AssocList.empty
    , vaccinationProgress = AssocList.empty
    }


{-| A nurse visit on the given date, where the given exam was recorded.
-}
nurseVisitWithExam : NominalDate -> ObstetricalExamValue -> AssembledData
nurseVisitWithExam date value =
    pregnancyVisit NurseEncounter date [] (examOn date value)


{-| The same visit, closed on the day it started.
-}
closedOnTheDay : AssembledData -> AssembledData
closedOnTheDay assembled =
    let
        encounter =
            assembled.encounter
    in
    { assembled | encounter = { encounter | endDate = Just encounter.startDate } }


{-| Whether the mother's alerts on the nurse Encounter / Activity pages show
the given alert when the visit is opened on the given date.
-}
motherAlertShown : AssembledData -> HighSeverityAlert -> Bool
motherAlertShown assembled alert =
    generateHighSeverityAlertData English False assembled alert /= Nothing


{-| Whether the progress report, opened on the given date from a CHW visit
(`True`) or a nurse visit (`False`), shows the given presentation alert.
-}
presentationAlertShown : Bool -> AssembledData -> ObstetricalDiagnosis -> Bool
presentationAlertShown isChw assembled diagnosis =
    generateObstetricalDiagnosisAlertData English isChw emptyPrenatalMeasurements assembled diagnosis /= Nothing


examWeekAlertsTest : Test
examWeekAlertsTest =
    describe "Exam-week alerts are judged at the week of the exam"
        [ fetalFindingTest "no fetal movement" FetalMovement noFetalMovement
        , fetalFindingTest "a fetal heart rate of 0" FetalHeartRate fetalHeartRateZero
        , fetalFindingFromEarlierVisitTest
        , chwPresentationTest
        , nurseVisitPresentationTest
        ]


{-| The mother's alerts for one fetal finding: the finding is recorded at
this visit's exam.
-}
fetalFindingTest : String -> HighSeverityAlert -> ObstetricalExamValue -> Test
fetalFindingTest finding alert exam =
    let
        shown assembled =
            motherAlertShown assembled alert
    in
    describe ("Mother's alerts: " ++ finding)
        [ test ("An exam at 18 weeks recording " ++ finding ++ " shows no alert, on the day") <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 18) exam)
                    |> Expect.equal False
        , test ("An exam at 18 weeks recording " ++ finding ++ " shows no alert when the visit is reopened after week 20") <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 18) exam)
                    |> Expect.equal False

        -- The same, with the visit closed on its day and reopened later for
        -- the lab results.
        , test ("An exam at 18 weeks recording " ++ finding ++ " shows no alert when the closed visit is reopened after week 20") <|
            \_ ->
                shown (closedOnTheDay (nurseVisitWithExam (onWeek 18) exam))
                    |> Expect.equal False

        -- The last day before week 20, reopened on the first day of week 20.
        , test ("An exam on the last day of week 19 recording " ++ finding ++ " shows no alert when the visit is reopened in week 20") <|
            \_ ->
                shown (nurseVisitWithExam (onWeekAndDay 19 6) exam)
                    |> Expect.equal False
        , test ("The same finding (" ++ finding ++ ") recorded at 21 weeks shows the alert, on the day") <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 21) exam)
                    |> Expect.equal True
        , test ("The same finding (" ++ finding ++ ") recorded at 21 weeks shows the alert when the visit is reopened later") <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 21) exam)
                    |> Expect.equal True

        -- Week 20 is the first week at which the finding is abnormal.
        , test ("An exam on the first day of week 20 recording " ++ finding ++ " shows the alert") <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 20) exam)
                    |> Expect.equal True
        , test "A normal exam at 21 weeks shows no alert" <|
            \_ ->
                shown (nurseVisitWithExam (onWeek 21) normalExam)
                    |> Expect.equal False

        -- With no LMP known, no week can be worked out.
        , test ("An exam recording " ++ finding ++ " shows no alert when the pregnancy has no LMP") <|
            \_ ->
                nurseVisitWithExam (onWeek 21) exam
                    |> (\assembled -> { assembled | globalLmpDate = Nothing })
                    |> shown
                    |> Expect.equal False
        ]


{-| The mother's alerts when this visit has no exam: they follow the latest
earlier nurse visit's exam, judged at that visit's week.
-}
fetalFindingFromEarlierVisitTest : Test
fetalFindingFromEarlierVisitTest =
    let
        visitAfter earlierVisits =
            pregnancyVisit NurseEncounter (onWeek 24) earlierVisits emptyPrenatalMeasurements

        bothShown assembled =
            ( motherAlertShown assembled FetalMovement
            , motherAlertShown assembled FetalHeartRate
            )

        bothAbnormal =
            { normalExam | fetalMovement = False, fetalHeartRate = 0 }
    in
    describe "Mother's alerts when this visit has no exam"
        [ test "When this visit has no exam, these alerts follow the latest earlier nurse visit's exam, judged at that visit's week: 18 weeks shows none" <|
            \_ ->
                visitAfter [ earlierNurseExam (onWeek 18) bothAbnormal ]
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "When this visit has no exam, these alerts follow the latest earlier nurse visit's exam, judged at that visit's week: 21 weeks shows both" <|
            \_ ->
                visitAfter [ earlierNurseExam (onWeek 21) bothAbnormal ]
                    |> bothShown
                    |> Expect.equal ( True, True )

        -- Reopened later still: the earlier visit's week does not move.
        , test "The latest earlier nurse visit's exam at 18 weeks shows no alert when this visit is reopened weeks later" <|
            \_ ->
                visitAfter [ earlierNurseExam (onWeek 18) bothAbnormal ]
                    |> bothShown
                    |> Expect.equal ( False, False )

        -- An older visit's abnormal exam is not what the alerts follow when a
        -- later visit's exam was normal.
        , test "A normal exam at the latest earlier nurse visit shows no alert, whatever an older visit recorded" <|
            \_ ->
                visitAfter
                    [ earlierNurseExam (onWeek 20) bothAbnormal
                    , earlierNurseExam (onWeek 22) normalExam
                    ]
                    |> bothShown
                    |> Expect.equal ( False, False )

        -- This visit's own exam, when there is one, wins over the earlier
        -- visit's, and is judged at this visit's week.
        , test "This visit's normal exam at 24 weeks shows no alert, whatever the earlier nurse visit recorded" <|
            \_ ->
                pregnancyVisit NurseEncounter
                    (onWeek 24)
                    [ earlierNurseExam (onWeek 21) bothAbnormal ]
                    (examOn (onWeek 24) normalExam)
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "This visit's exam at 18 weeks shows no alert when reopened after week 20, after an earlier normal nurse visit" <|
            \_ ->
                pregnancyVisit NurseEncounter
                    (onWeek 18)
                    [ earlierNurseExam (onWeek 14) normalExam ]
                    (examOn (onWeek 18) bothAbnormal)
                    |> bothShown
                    |> Expect.equal ( False, False )

        -- The first visit of the pregnancy, without an exam.
        , test "No exam at this visit and no earlier nurse visit shows no alert" <|
            \_ ->
                visitAfter []
                    |> bothShown
                    |> Expect.equal ( False, False )
        ]


{-| The presentation alerts on the CHW progress report. The CHW visit records
no obstetrical exam, so the report reads the latest nurse visit's exam.
-}
chwPresentationTest : Test
chwPresentationTest =
    let
        chwReport chwVisitDate earlierVisits =
            pregnancyVisit ChwThirdPlusEncounter chwVisitDate earlierVisits emptyPrenatalMeasurements

        bothShown assembled =
            ( presentationAlertShown True assembled DiagnosisFetusBreech
            , presentationAlertShown True assembled DiagnosisFetusTransverse
            )

        alertFor presentation openedOn examDate =
            chwReport openedOn [ earlierNurseExam examDate (withPresentation presentation) ]
                |> bothShown
    in
    describe "CHW progress report: breech and transverse presentation"
        [ test "On the CHW progress report, a breech presentation recorded at a nurse visit before week 32 shows no alert, even when the report is opened after week 32" <|
            \_ ->
                alertFor FetalBreech (onWeek 34) (onWeek 30)
                    |> Expect.equal ( False, False )
        , test "On the CHW progress report, a transverse presentation recorded at a nurse visit before week 32 shows no alert, even when the report is opened after week 32" <|
            \_ ->
                alertFor Transverse (onWeek 34) (onWeek 30)
                    |> Expect.equal ( False, False )

        -- The last day before week 32, with the report opened in week 32.
        , test "A breech presentation recorded on the last day of week 31 shows no alert when the report is opened in week 32" <|
            \_ ->
                alertFor FetalBreech (onWeek 32) (onWeekAndDay 31 6)
                    |> Expect.equal ( False, False )
        , test "A transverse presentation recorded on the last day of week 31 shows no alert when the report is opened in week 32" <|
            \_ ->
                alertFor Transverse (onWeek 32) (onWeekAndDay 31 6)
                    |> Expect.equal ( False, False )
        , test "A breech presentation recorded at 30 weeks shows no alert on a report opened at 31 weeks" <|
            \_ ->
                alertFor FetalBreech (onWeek 31) (onWeek 30)
                    |> Expect.equal ( False, False )
        , test "A breech presentation recorded at 32 weeks or later shows the alert" <|
            \_ ->
                alertFor FetalBreech (onWeek 34) (onWeek 32)
                    |> Expect.equal ( True, False )
        , test "A transverse presentation recorded at 32 weeks or later shows the alert" <|
            \_ ->
                alertFor Transverse (onWeek 34) (onWeek 32)
                    |> Expect.equal ( False, True )
        , test "A breech presentation recorded at 33 weeks shows the alert on a report opened the same day" <|
            \_ ->
                alertFor FetalBreech (onWeek 33) (onWeek 33)
                    |> Expect.equal ( True, False )
        , test "A head-down presentation recorded at 33 weeks shows neither alert" <|
            \_ ->
                alertFor Cephalic (onWeek 34) (onWeek 33)
                    |> Expect.equal ( False, False )

        -- The report follows the latest nurse visit, so an older breech
        -- finding at 33 weeks is replaced by a head-down one at 35.
        , test "A head-down presentation at the latest nurse visit shows no alert, whatever an older visit recorded" <|
            \_ ->
                chwReport (onWeek 36)
                    [ earlierNurseExam (onWeek 33) (withPresentation FetalBreech)
                    , earlierNurseExam (onWeek 35) normalExam
                    ]
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "No nurse visit before the CHW visit shows no alert" <|
            \_ ->
                chwReport (onWeek 34) []
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "A breech presentation at 33 weeks shows no alert when the pregnancy has no LMP" <|
            \_ ->
                chwReport (onWeek 34) [ earlierNurseExam (onWeek 33) (withPresentation FetalBreech) ]
                    |> (\assembled -> { assembled | globalLmpDate = Nothing })
                    |> bothShown
                    |> Expect.equal ( False, False )
        ]


{-| The presentation alerts on a progress report opened from a nurse visit
that recorded its own exam. The issue lists this check as using today's week
too.
-}
nurseVisitPresentationTest : Test
nurseVisitPresentationTest =
    let
        bothShown assembled =
            ( presentationAlertShown False assembled DiagnosisFetusBreech
            , presentationAlertShown False assembled DiagnosisFetusTransverse
            )
    in
    describe "Nurse visit progress report: the visit's own exam"
        [ test "A breech presentation recorded at this nurse visit at 30 weeks shows no alert when the report is opened after week 32" <|
            \_ ->
                nurseVisitWithExam (onWeek 30) (withPresentation FetalBreech)
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "A transverse presentation recorded at this nurse visit at 30 weeks shows no alert when the report is opened after week 32" <|
            \_ ->
                nurseVisitWithExam (onWeek 30) (withPresentation Transverse)
                    |> bothShown
                    |> Expect.equal ( False, False )
        , test "A breech presentation recorded at this nurse visit at 32 weeks shows the alert" <|
            \_ ->
                nurseVisitWithExam (onWeek 32) (withPresentation FetalBreech)
                    |> bothShown
                    |> Expect.equal ( True, False )
        , test "A transverse presentation recorded at this nurse visit at 33 weeks shows the alert when the report is opened later" <|
            \_ ->
                nurseVisitWithExam (onWeek 33) (withPresentation Transverse)
                    |> bothShown
                    |> Expect.equal ( False, True )
        ]


{-| prenatalPhaseOnPage answers "which part of THIS visit does the page show?"
for the visit a just-saved result belongs to. The app checks that part for
completion, and opens the visit's progress report when it is complete, only
when the answer is `Just`. So `Nothing` means "never open a progress report
for this result".

Scenario behind the defect: at today's antenatal visit, Laboratory > "Complete
previous tests" saves the result of a test sent at an earlier visit. The
result is stored on the EARLIER visit, and the app has already returned the
nurse to today's Laboratory page when the revision arrives. The page shows
today's visit, not the earlier one, so the answer for the earlier visit must
be `Nothing`. A visit's own pages keep their answer.

Criteria about stored data (the earlier visit's end date, where the result is
stored, today's visit staying open with its activities) are not reachable
from this function and are not tested here.

-}
prenatalPhaseOnPageTest : Test
prenatalPhaseOnPageTest =
    let
        todaysVisitId =
            toEntityUuid "todays-visit"

        earlierVisitId =
            toEntityUuid "earlier-visit"
    in
    describe "prenatalPhaseOnPage"
        [ describe "After saving an earlier visit's result from today's Laboratory, the nurse stays on today's visit"
            [ -- The page "Complete previous tests" returns to right after Save.
              test "After saving an earlier visit's result from today's Laboratory, the earlier visit's progress report does not open" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalActivityPage todaysVisitId Laboratory))
                        |> Expect.equal Nothing

            -- The revision can also arrive before the redirect, while the
            -- nurse is still on the labs history page of today's visit.
            , test "An earlier visit's result arriving on today's Complete previous tests page does not open a progress report" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalLabsHistoryPage todaysVisitId earlierVisitId TestHemoglobin))
                        |> Expect.equal Nothing

            -- The nurse may have left Laboratory for today's activity list.
            , test "An earlier visit's result arriving on today's activity list does not open a progress report" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalEncounterPage todaysVisitId))
                        |> Expect.equal Nothing
            ]
        , describe "On a visit's own pages, a result that leaves nothing to do in that part of the visit still opens that visit's progress report"
            [ test "At the exam: a visit's own activity list checks the exam" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalEncounterPage todaysVisitId))
                        |> Expect.equal (Just PrenatalEncounterPhaseInitial)

            -- Saving today's own lab entry on today's Laboratory page.
            , test "At the exam: a visit's own Laboratory activity checks the exam" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalActivityPage todaysVisitId Laboratory))
                        |> Expect.equal (Just PrenatalEncounterPhaseInitial)
            , test "At the exam: a visit's own Examination activity checks the exam" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalActivityPage todaysVisitId Examination))
                        |> Expect.equal (Just PrenatalEncounterPhaseInitial)

            -- Opening an earlier visit's own pages (not from today's
            -- Laboratory) still checks that earlier visit.
            , test "At the exam: an earlier visit's own activity page checks that visit's exam" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalActivityPage earlierVisitId NextSteps))
                        |> Expect.equal (Just PrenatalEncounterPhaseInitial)
            , test "At lab results: a visit's own lab results list checks lab results" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalRecurrentEncounterPage earlierVisitId))
                        |> Expect.equal (Just PrenatalEncounterPhaseRecurrent)
            , test "At lab results: a visit's own Lab Results activity checks lab results" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalRecurrentActivityPage earlierVisitId LabResults))
                        |> Expect.equal (Just PrenatalEncounterPhaseRecurrent)
            , test "At lab results: a visit's own recurrent Next Steps activity checks lab results" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalRecurrentActivityPage earlierVisitId RecurrentNextSteps))
                        |> Expect.equal (Just PrenatalEncounterPhaseRecurrent)
            ]
        , describe "A result for another visit that arrives while the nurse is on a visit's pages never opens a progress report"
            [ test "On another visit's activity list" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalEncounterPage todaysVisitId))
                        |> Expect.equal Nothing
            , test "On another visit's Examination activity" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalActivityPage todaysVisitId Examination))
                        |> Expect.equal Nothing

            -- The other direction: a result for today's visit arriving while
            -- the nurse is on the earlier visit's pages.
            , test "Today's result on the earlier visit's activity page" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalActivityPage earlierVisitId Laboratory))
                        |> Expect.equal Nothing
            , test "On another visit's lab results list" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalRecurrentEncounterPage earlierVisitId))
                        |> Expect.equal Nothing
            , test "On another visit's Lab Results activity" <|
                \_ ->
                    prenatalPhaseOnPage todaysVisitId (UserPage (PrenatalRecurrentActivityPage earlierVisitId LabResults))
                        |> Expect.equal Nothing
            , test "On another visit's recurrent Next Steps activity" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (PrenatalRecurrentActivityPage todaysVisitId RecurrentNextSteps))
                        |> Expect.equal Nothing
            ]
        , describe "Pages that show no part of a visit never open a progress report"
            [ -- The progress report page itself, for the same visit.
              test "The visit's own progress report page" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage (ClinicalProgressReportPage (InitiatorEncounterPage earlierVisitId) earlierVisitId))
                        |> Expect.equal Nothing
            , test "The PIN page" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId PinCodePage
                        |> Expect.equal Nothing
            , test "The clinical page" <|
                \_ ->
                    prenatalPhaseOnPage earlierVisitId (UserPage ClinicalPage)
                        |> Expect.equal Nothing
            ]
        ]



-- WHAT THE WAIT STEP SAYS THE PATIENT WAITS FOR
--
-- The labs results record lists the tests performed at the visit, and those of
-- them already completed. A lab test is completed once its result is entered,
-- and the scheduled blood pressure recheck (`TestVitalsRecheck`) once it is
-- done. Only what is performed and not completed is still awaited, and each
-- message on Wait is about something still awaited.


{-| The messages on Wait, for a record with the given performed tests, and the
given completed ones.
-}
waitMessages : List LaboratoryTest -> List LaboratoryTest -> { labsResults : Bool, vitalsRecheck : Bool }
waitMessages performed completed =
    resolveWaitReasons (TestFixtures.labsEntry currentDate performed completed)


onlyLabsMessage : { labsResults : Bool, vitalsRecheck : Bool }
onlyLabsMessage =
    { labsResults = True, vitalsRecheck = False }


onlyRecheckMessage : { labsResults : Bool, vitalsRecheck : Bool }
onlyRecheckMessage =
    { labsResults = False, vitalsRecheck = True }


bothMessages : { labsResults : Bool, vitalsRecheck : Bool }
bothMessages =
    { labsResults = True, vitalsRecheck = True }


noMessage : { labsResults : Bool, vitalsRecheck : Bool }
noMessage =
    { labsResults = False, vitalsRecheck = False }


{-| Every test with a result to enter, which is all but the recheck.
-}
allLabTests : List LaboratoryTest
allLabTests =
    [ TestBloodGpRs
    , TestCreatinine
    , TestHIV
    , TestHIVPCR
    , TestHemoglobin
    , TestHepatitisB
    , TestLipidPanel
    , TestLiverFunction
    , TestMalaria
    , TestPartnerHIV
    , TestRandomBloodSugar
    , TestSyphilis
    , TestUrineDipstick
    ]


{-| Expects the same messages for every lab test, naming the tests that differ.
-}
expectForEveryLabTest : { labsResults : Bool, vitalsRecheck : Bool } -> (LaboratoryTest -> { labsResults : Bool, vitalsRecheck : Bool }) -> Expect.Expectation
expectForEveryLabTest expected messagesFor =
    allLabTests
        |> List.filter (\labTest -> messagesFor labTest /= expected)
        |> Expect.equal []


waitReasonsTest : Test
waitReasonsTest =
    describe "Wait messages"
        [ describe "When only the blood pressure recheck is awaited, Wait shows the recheck message and no message about labs"
            [ test "one lab test was performed, and its result is entered" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin ]
                        |> Expect.equal onlyRecheckMessage
            , test "several lab tests were performed, and all results are entered" <|
                \_ ->
                    waitMessages [ TestVitalsRecheck, TestHemoglobin, TestMalaria, TestSyphilis ] [ TestSyphilis, TestHemoglobin, TestMalaria ]
                        |> Expect.equal onlyRecheckMessage
            , test "whichever lab test was performed and has its result entered" <|
                \_ ->
                    expectForEveryLabTest onlyRecheckMessage
                        (\labTest -> waitMessages [ labTest, TestVitalsRecheck ] [ labTest ])
            , test "no lab test was performed" <|
                \_ ->
                    waitMessages [ TestVitalsRecheck ] []
                        |> Expect.equal onlyRecheckMessage

            -- The nurse saved Wait, and a result asks for review: neither
            -- makes an entered result awaited again.
            , test "the patient was notified, and the entered results await review" <|
                \_ ->
                    let
                        entry =
                            TestFixtures.labsEntry currentDate [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin ]
                    in
                    resolveWaitReasons
                        { entry
                            | patientNotified = True
                            , reviewState = Just LabsResultsReviewRequested
                            , testsWithFollowUp = Just (EverySet.singleton TestHemoglobin)
                        }
                        |> Expect.equal onlyRecheckMessage
            ]
        , describe "When only lab results are awaited, Wait shows the labs message and no recheck message"
            [ test "one result is awaited, and no recheck was scheduled" <|
                \_ ->
                    waitMessages [ TestHemoglobin ] []
                        |> Expect.equal onlyLabsMessage
            , test "whichever lab test is awaited" <|
                \_ ->
                    expectForEveryLabTest onlyLabsMessage
                        (\labTest -> waitMessages [ labTest ] [])
            ]
        , describe "When both are awaited, both messages are shown"
            [ test "one result and the recheck are awaited" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestVitalsRecheck ] []
                        |> Expect.equal bothMessages
            , test "whichever lab test is awaited with the recheck" <|
                \_ ->
                    expectForEveryLabTest bothMessages
                        (\labTest -> waitMessages [ labTest, TestVitalsRecheck ] [])
            ]
        , describe "When some lab results are entered and at least one is still awaited, the labs message is shown"
            [ test "one of two results is entered, and no recheck was scheduled" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestMalaria ] [ TestHemoglobin ]
                        |> Expect.equal onlyLabsMessage
            , test "one of two results is entered, and the recheck is awaited" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestMalaria, TestVitalsRecheck ] [ TestMalaria ]
                        |> Expect.equal bothMessages
            , test "all results but one are entered, whichever one it is" <|
                \_ ->
                    expectForEveryLabTest onlyLabsMessage
                        (\labTest -> waitMessages allLabTests (List.filter ((/=) labTest) allLabTests))
            ]
        , describe "When the recheck is already done and a lab result is still awaited, the recheck message is not shown"
            [ test "the only lab result is awaited" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestVitalsRecheck ] [ TestVitalsRecheck ]
                        |> Expect.equal onlyLabsMessage
            , test "one of two lab results is entered as well" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestMalaria, TestVitalsRecheck ] [ TestHemoglobin, TestVitalsRecheck ]
                        |> Expect.equal onlyLabsMessage
            ]
        , describe "When nothing is awaited, there is neither message"
            [ test "nothing was performed" <|
                \_ ->
                    waitMessages [] []
                        |> Expect.equal noMessage
            , test "the only lab result is entered" <|
                \_ ->
                    waitMessages [ TestHemoglobin ] [ TestHemoglobin ]
                        |> Expect.equal noMessage
            , test "the lab result is entered, and the recheck is done" <|
                \_ ->
                    waitMessages [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin, TestVitalsRecheck ]
                        |> Expect.equal noMessage
            ]
        ]


waitStepAppearsTest : Test
waitStepAppearsTest =
    let
        measurementsWith performed completed =
            { borderlineReading
                | labsResults = TestFixtures.wrapMeasurement currentDate (TestFixtures.labsEntry currentDate performed completed)
            }

        shownAtFirstVisit performed completed =
            measurementsWith performed completed
                |> antenatalVisit []
                |> waitTaskShown
    in
    describe "When the Wait step appears does not change"
        [ test "it appears while the recheck, a lab result, or both are awaited" <|
            \_ ->
                [ shownAtFirstVisit [ TestVitalsRecheck ] []
                , shownAtFirstVisit [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin ]
                , shownAtFirstVisit [ TestHemoglobin ] []
                , shownAtFirstVisit [ TestHemoglobin, TestVitalsRecheck ] []
                , shownAtFirstVisit [ TestHemoglobin, TestMalaria ] [ TestHemoglobin ]
                , shownAtFirstVisit [ TestHemoglobin, TestVitalsRecheck ] [ TestVitalsRecheck ]
                ]
                    |> Expect.equal (List.repeat 6 True)
        , test "it appears at a later visit while only the recheck is awaited" <|
            \_ ->
                measurementsWith [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin ]
                    |> antenatalVisit oneUneventfulEarlierVisit
                    |> waitTaskShown
                    |> Expect.equal True
        , test "it does not appear once every result is entered and the recheck is done" <|
            \_ ->
                [ shownAtFirstVisit [ TestHemoglobin ] [ TestHemoglobin ]
                , shownAtFirstVisit [ TestVitalsRecheck ] [ TestVitalsRecheck ]
                , shownAtFirstVisit [ TestHemoglobin, TestVitalsRecheck ] [ TestHemoglobin, TestVitalsRecheck ]
                ]
                    |> Expect.equal (List.repeat 3 False)
        , test "it does not appear when nothing was performed, with or without a labs results record" <|
            \_ ->
                [ shownAtFirstVisit [] []
                , waitTaskShown (antenatalVisit [] borderlineReading)
                ]
                    |> Expect.equal [ False, False ]
        , test "it does not appear at a postpartum visit, or at a CHW visit" <|
            \_ ->
                [ postpartumVisit [] (measurementsWith [ TestHemoglobin, TestVitalsRecheck ] [])
                , nurseVisit ChwFirstEncounter (24 * 7) [] (measurementsWith [ TestHemoglobin, TestVitalsRecheck ] [])
                ]
                    |> List.map waitTaskShown
                    |> Expect.equal [ False, False ]

        -- Severe preeclampsia sends the patient to hospital, so she does not wait.
        , test "it does not appear when the patient is referred to hospital" <|
            \_ ->
                let
                    visit =
                        antenatalVisit [] (measurementsWith [ TestHemoglobin, TestVitalsRecheck ] [])

                    encounter =
                        visit.encounter
                in
                { visit | encounter = { encounter | diagnoses = EverySet.singleton DiagnosisSeverePreeclampsiaInitialPhase } }
                    |> waitTaskShown
                    |> Expect.equal False
        ]


all : Test
all =
    describe "Prenatal tests"
        [ examWeekAlertsTest
        , isPregnancyActiveTest
        , marginalBloodPressureConditionTest
        , pregnancyConcludedInTodaysPostpartumVisitTest
        , prenatalPhaseOnPageTest
        , resolveChwVisitButtonsTest
        , resolveNurseVisitButtonsTest
        , resolveShownPregnancyTest
        , vitalsRecheckTest
        , waitReasonsTest
        , waitStepAppearsTest
        , changedYesNoReferralTest
        , changedSendToHealthCenterTest
        ]



-- A SAVED REFERRAL ANSWER CHANGED BETWEEN YES AND NO
--
-- The nurse's Referral asks, for each place, "referred?" and then follow-up
-- questions that belong to one answer only: "referral form handed" and
-- "accompanied" belong to Yes, the reason for not referring ("Why not?")
-- belongs to No. The CHW's Send to health centre asks the same for the health
-- centre. Both are stored on one Send to HC record. When a saved answer is
-- changed and the form saved again, the record must hold only the follow-up
-- answers of the new answer, and the answers for other places stay.
--
-- Every scenario drives the page's update and Save the way the screen does:
-- each tap is a message built from the form the screen shows at that moment
-- (the form in the model laid over the stored record), sent to the part's real
-- update function, and Save stores what the part's save function returns from
-- the form in the model. The exam is the first part of the visit
-- (Pages.Prenatal.Activity), the lab results part is
-- Pages.Prenatal.RecurrentActivity; both read and write the same record.


referralDate : NominalDate
referralDate =
    Date.fromCalendarDate 2026 Time.Oct 1


referralEncounterId : PrenatalEncounterId
referralEncounterId =
    toEntityUuid "referral-encounter"


referralDb : Maybe PrenatalReferralValue -> ModelIndexedDb
referralDb saved =
    { emptyModelIndexedDb
        | prenatalMeasurements =
            AssocList.singleton referralEncounterId
                (RemoteData.Success { emptyPrenatalMeasurements | sendToHC = Maybe.andThen (TestFixtures.wrapMeasurement referralDate) saved })
    }


{-| The pieces of one part of the visit that the nurse's taps go through.
-}
type alias ReferralPart msg model =
    { emptyModel : model
    , formShown : ReferralForm -> Maybe PrenatalReferralValue -> ReferralForm
    , modelForm : model -> ReferralForm
    , save : Maybe PrenatalReferralValue -> ReferralForm -> Maybe PrenatalReferralValue
    , setBool : (Bool -> ReferralForm -> ReferralForm) -> Bool -> msg
    , setReason : Maybe ReasonForNonReferral -> ReferralFacility -> ReasonForNonReferral -> msg
    , update : ModelIndexedDb -> msg -> model -> model
    }


examPart : ReferralPart Initial.Msg Initial.Model
examPart =
    { emptyModel = Initial.emptyModel
    , formShown = referralFormWithDefaultInitialPhase
    , modelForm = .nextStepsData >> .referralForm
    , save = toPrenatalReferralValueWithDefaultInitialPhase
    , setBool = Initial.SetReferralBoolInput
    , setReason = Initial.SetFacilityNonReferralReason
    , update =
        \db msg model ->
            ActivityUpdate.update referralDate SiteRwanda referralEncounterId db msg model
                |> (\( updated, _, _ ) -> updated)
    }


labResultsPart : ReferralPart Recurrent.Msg Recurrent.Model
labResultsPart =
    { emptyModel = Recurrent.emptyModel
    , formShown = referralFormWithDefaultRecurrentPhase
    , modelForm = .nextStepsData >> .referralForm
    , save = toPrenatalReferralValueWithDefaultRecurrentPhase
    , setBool = Recurrent.SetReferralBoolInput
    , setReason = Recurrent.SetFacilityNonReferralReason
    , update =
        \db msg model ->
            RecurrentUpdate.update referralEncounterId False db msg model
                |> (\( updated, _, _ ) -> updated)
    }


{-| The part's model after the nurse's taps, opened on a fresh model with the
given record saved.
-}
referralModelAfter : ReferralPart msg model -> Maybe PrenatalReferralValue -> List (ReferralForm -> msg) -> model
referralModelAfter part saved taps =
    List.foldl
        (\tap model ->
            part.update (referralDb saved) (tap (part.formShown (part.modelForm model) saved)) model
        )
        part.emptyModel
        taps


{-| The form the part shows after the nurse's taps.
-}
referralShownAfter : ReferralPart msg model -> Maybe PrenatalReferralValue -> List (ReferralForm -> msg) -> ReferralForm
referralShownAfter part saved taps =
    part.formShown (part.modelForm (referralModelAfter part saved taps)) saved


{-| The record after the nurse's taps and a tap on Save. When the save function
gives no record, nothing is written and the saved record stays.
-}
referralSavedBy : ReferralPart msg model -> Maybe PrenatalReferralValue -> List (ReferralForm -> msg) -> Maybe PrenatalReferralValue
referralSavedBy part saved taps =
    Maybe.Extra.or (part.save saved (part.modelForm (referralModelAfter part saved taps))) saved


{-| One place of the nurse's Referral, with what its taps do to the form, as
the Referral form sets it, and how the record stores its answers.
-}
type alias Place =
    { name : String
    , facility : ReferralFacility
    , setReferred : Bool -> ReferralForm -> ReferralForm
    , setFormHanded : Bool -> ReferralForm -> ReferralForm
    , setAccompanied : Maybe (Bool -> ReferralForm -> ReferralForm)
    , referredSign : ReferToFacilitySign
    , formSign : ReferToFacilitySign
    , accompaniedSign : Maybe ReferToFacilitySign
    , reasonSign : ReasonForNonReferral -> NonReferralSign
    }


hospitalPlace : Place
hospitalPlace =
    { name = "hospital"
    , facility = FacilityHospital
    , setReferred = \value form -> { form | referToHospital = Just value, referralFormHospital = Nothing }
    , setFormHanded = \value form -> { form | referralFormHospital = Just value }
    , setAccompanied = Nothing
    , referredSign = ReferToHospital
    , formSign = ReferralFormHospital
    , accompaniedSign = Nothing
    , reasonSign = NonReferralReasonHospital
    }


mentalHealthSpecialistPlace : Place
mentalHealthSpecialistPlace =
    { name = "mental health specialist"
    , facility = FacilityMentalHealthSpecialist
    , setReferred =
        \value form ->
            { form
                | referToMentalHealthSpecialist = Just value
                , referralFormMentalHealthSpecialist = Nothing
                , accompanyToMentalHealthSpecialist = Nothing
            }
    , setFormHanded = \value form -> { form | referralFormMentalHealthSpecialist = Just value }
    , setAccompanied = Just (\value form -> { form | accompanyToMentalHealthSpecialist = Just value })
    , referredSign = ReferToMentalHealthSpecialist
    , formSign = ReferralFormMentalHealthSpecialist
    , accompaniedSign = Just AccompanyToMentalHealthSpecialist
    , reasonSign = NonReferralReasonMentalHealthSpecialist
    }


arvProgramPlace : Place
arvProgramPlace =
    { name = "ARV program"
    , facility = FacilityARVProgram
    , setReferred =
        \value form ->
            { form
                | referToARVProgram = Just value
                , referralFormARVProgram = Nothing
                , accompanyToARVProgram = Nothing
            }
    , setFormHanded = \value form -> { form | referralFormARVProgram = Just value }
    , setAccompanied = Just (\value form -> { form | accompanyToARVProgram = Just value })
    , referredSign = ReferToARVProgram
    , formSign = ReferralFormARVProgram
    , accompaniedSign = Just AccompanyToARVProgram
    , reasonSign = NonReferralReasonARVProgram
    }


ncdProgramPlace : Place
ncdProgramPlace =
    { name = "NCD program"
    , facility = FacilityNCDProgram
    , setReferred =
        \value form ->
            { form
                | referToNCDProgram = Just value
                , referralFormNCDProgram = Nothing
                , accompanyToNCDProgram = Nothing
            }
    , setFormHanded = \value form -> { form | referralFormNCDProgram = Just value }
    , setAccompanied = Just (\value form -> { form | accompanyToNCDProgram = Just value })
    , referredSign = ReferToNCDProgram
    , formSign = ReferralFormNCDProgram
    , accompaniedSign = Just AccompanyToNCDProgram
    , reasonSign = NonReferralReasonNCDProgram
    }


ultrasoundPlace : Place
ultrasoundPlace =
    { name = "ultrasound"
    , facility = FacilityUltrasound
    , setReferred = \value form -> { form | referToUltrasound = Just value, referralFormUltrasound = Nothing }
    , setFormHanded = \value form -> { form | referralFormUltrasound = Just value }
    , setAccompanied = Nothing
    , referredSign = ReferToUltrasound
    , formSign = ReferralFormUltrasound
    , accompaniedSign = Nothing
    , reasonSign = NonReferralReasonUltrasound
    }


allPlaces : List Place
allPlaces =
    [ hospitalPlace, mentalHealthSpecialistPlace, arvProgramPlace, ncdProgramPlace, ultrasoundPlace ]


{-| The nurse answers Yes for the place, hands the form and, where asked,
accompanies the patient.
-}
placeYes : ReferralPart msg model -> Place -> List (ReferralForm -> msg)
placeYes part place =
    [ \_ -> part.setBool place.setReferred True
    , \_ -> part.setBool place.setFormHanded True
    ]
        ++ (place.setAccompanied
                |> Maybe.map (\setAccompanied -> [ \_ -> part.setBool setAccompanied True ])
                |> Maybe.withDefault []
           )


{-| The nurse answers No for the place and picks a reason. The screen sends the
reason it shows as the one being replaced.
-}
placeNo : ReferralPart msg model -> Place -> ReasonForNonReferral -> List (ReferralForm -> msg)
placeNo part place reason =
    [ \_ -> part.setBool place.setReferred False
    , \form -> part.setReason (shownReasonFor place form) place.facility reason
    ]


{-| The reason the form shows under "Why not?" for the place. Nothing is the
question with no answer.
-}
shownReasonFor : Place -> ReferralForm -> Maybe ReasonForNonReferral
shownReasonFor place form =
    getCurrentReasonForNonReferral place.reasonSign form.facilityNonReferralReasons


{-| The reason for not referring to the place that the record stores. Nothing
when it stores none.
-}
storedReasonFor : Place -> Maybe PrenatalReferralValue -> Maybe ReasonForNonReferral
storedReasonFor place =
    Maybe.andThen .facilityNonReferralReasons
        >> getCurrentReasonForNonReferral place.reasonSign


storesSign : ReferToFacilitySign -> Maybe PrenatalReferralValue -> Bool
storesSign sign =
    Maybe.andThen .referToFacilitySigns
        >> Maybe.map (EverySet.member sign)
        >> Maybe.withDefault False


{-| What the record stores for the place: referred, form handed, accompanied
(False where the place does not ask it), and the reason for not referring.
-}
type alias PlaceAnswer =
    { referred : Bool
    , formHanded : Bool
    , accompanied : Bool
    , reason : Maybe ReasonForNonReferral
    }


storedAnswerFor : Place -> Maybe PrenatalReferralValue -> PlaceAnswer
storedAnswerFor place stored =
    { referred = storesSign place.referredSign stored
    , formHanded = storesSign place.formSign stored
    , accompanied =
        Maybe.map (\sign -> storesSign sign stored) place.accompaniedSign
            |> Maybe.withDefault False
    , reason = storedReasonFor place stored
    }


{-| A place referred with the form handed and, where asked, accompanied.
-}
referredAnswer : Place -> PlaceAnswer
referredAnswer place =
    { referred = True
    , formHanded = True
    , accompanied = Maybe.Extra.isJust place.accompaniedSign
    , reason = Nothing
    }


notReferredAnswer : ReasonForNonReferral -> PlaceAnswer
notReferredAnswer reason =
    { referred = False
    , formHanded = False
    , accompanied = False
    , reason = Just reason
    }


examNotReferred : Place -> Maybe PrenatalReferralValue
examNotReferred place =
    referralSavedBy examPart Nothing (placeNo examPart place ClientRefused)


examReferred : Place -> Maybe PrenatalReferralValue
examReferred place =
    referralSavedBy examPart Nothing (placeYes examPart place)


{-| An exam record answering every place: the hospital and the ARV program
not referred, the others referred.
-}
examAllPlaces : Maybe PrenatalReferralValue
examAllPlaces =
    referralSavedBy examPart
        Nothing
        (placeNo examPart hospitalPlace ClientRefused
            ++ placeYes examPart mentalHealthSpecialistPlace
            ++ placeNo examPart arvProgramPlace NoAmbulance
            ++ placeYes examPart ncdProgramPlace
            ++ placeYes examPart ultrasoundPlace
        )


{-| The record after it is written to the device's database and read back,
which a reload and a sync both do.
-}
referralAfterReload : Maybe PrenatalReferralValue -> Maybe PrenatalReferralValue
referralAfterReload stored =
    Maybe.andThen (TestFixtures.wrapMeasurement referralDate) stored
        |> Maybe.andThen
            (Tuple.second
                >> encodePrenatalSendToHC
                >> Json.Encode.object
                >> Json.Decode.decodeValue decodePrenatalSendToHc
                >> Result.toMaybe
            )
        |> Maybe.map .value


{-| A record saved by an earlier release that kept the reason for not
referring beside a Yes: the place is referred with the form handed, and a
reason is stored for it too. The part answering the hospital is not stored.
-}
referredWithStaleReason : Place -> Maybe PrenatalReferralValue
referredWithStaleReason place =
    Just
        { sendToHCSigns = Just EverySet.empty
        , reasonForNotSendingToHC = Nothing
        , referToFacilitySigns =
            Just
                (EverySet.fromList
                    ([ place.referredSign, place.formSign ] ++ Maybe.Extra.toList place.accompaniedSign)
                )
        , facilityNonReferralReasons = Just (EverySet.singleton (place.reasonSign ClientRefused))
        , hospitalReferralPhase = Nothing
        }


{-| A record saved before the part answering the hospital was stored, with the
hospital not referred for the given reason.
-}
legacyHospitalNotReferred : ReasonForNonReferral -> Maybe PrenatalReferralValue
legacyHospitalNotReferred reason =
    Just
        { sendToHCSigns = Just EverySet.empty
        , reasonForNotSendingToHC = Nothing
        , referToFacilitySigns = Just (EverySet.singleton NoReferToFacilitySigns)
        , facilityNonReferralReasons = Just (EverySet.singleton (NonReferralReasonHospital reason))
        , hospitalReferralPhase = Nothing
        }


legacyHospitalReferred : Maybe PrenatalReferralValue
legacyHospitalReferred =
    Just
        { sendToHCSigns = Just EverySet.empty
        , reasonForNotSendingToHC = Nothing
        , referToFacilitySigns = Just (EverySet.fromList [ ReferToHospital, ReferralFormHospital ])
        , facilityNonReferralReasons = Nothing
        , hospitalReferralPhase = Nothing
        }


labResultsHospitalNotReferred : Maybe PrenatalReferralValue -> Maybe PrenatalReferralValue
labResultsHospitalNotReferred saved =
    referralSavedBy labResultsPart saved (placeNo labResultsPart hospitalPlace NoAmbulance)


labResultsHospitalReferred : Maybe PrenatalReferralValue -> Maybe PrenatalReferralValue
labResultsHospitalReferred saved =
    referralSavedBy labResultsPart saved (placeYes labResultsPart hospitalPlace)


{-| Records whose hospital answer is a No with a reason that the lab results
part shows again for a change: it answered the hospital itself, or the record
says nothing about which part answered.
-}
labResultsHospitalNoRecords : List ( String, Maybe PrenatalReferralValue )
labResultsHospitalNoRecords =
    [ ( "lab results did not refer, nothing before", labResultsHospitalNotReferred Nothing )
    , ( "exam did not refer with another reason, lab results did not refer", labResultsHospitalNotReferred (examNotReferred hospitalPlace) )
    , ( "exam referred, lab results did not refer", labResultsHospitalNotReferred (examReferred hospitalPlace) )
    , ( "lab results did not refer, read back after a reload", referralAfterReload (labResultsHospitalNotReferred Nothing) )
    , ( "record saved before the part answering the hospital was stored, not referred", legacyHospitalNotReferred NoAmbulance )
    ]


labResultsHospitalYesRecords : List ( String, Maybe PrenatalReferralValue )
labResultsHospitalYesRecords =
    [ ( "lab results referred, nothing before", labResultsHospitalReferred Nothing )
    , ( "exam did not refer, lab results referred", labResultsHospitalReferred (examNotReferred hospitalPlace) )
    , ( "lab results referred, read back after a reload", referralAfterReload (labResultsHospitalReferred Nothing) )
    , ( "record saved before the part answering the hospital was stored, referred", legacyHospitalReferred )
    ]


{-| Whether two records hold the same answers: the same signs and reasons in
any order, the same reason for not sending to the health centre, and the same
part marked as having answered the hospital. A missing set counts as empty.
-}
sameReferralRecord : Maybe PrenatalReferralValue -> Maybe PrenatalReferralValue -> Bool
sameReferralRecord first second =
    let
        members get =
            Maybe.andThen get >> Maybe.map EverySet.toList >> Maybe.withDefault []

        containsAll xs ys =
            List.all (\x -> List.member x ys) xs

        same get =
            containsAll (members get first) (members get second)
                && containsAll (members get second) (members get first)
    in
    (Maybe.Extra.isJust first == Maybe.Extra.isJust second)
        && same .sendToHCSigns
        && same .referToFacilitySigns
        && same .facilityNonReferralReasons
        && (Maybe.andThen .reasonForNotSendingToHC first == Maybe.andThen .reasonForNotSendingToHC second)
        && (Maybe.andThen .hospitalReferralPhase first == Maybe.andThen .hospitalReferralPhase second)


forEachPlace : String -> (Place -> Expect.Expectation) -> List Test
forEachPlace name expectation =
    List.map (\place -> test (place.name ++ ": " ++ name) <| \_ -> expectation place) allPlaces


changedYesNoReferralTest : Test
changedYesNoReferralTest =
    describe "Prenatal (nurse) Referral: a saved Yes/No answer changed and saved again"
        [ describe "Prenatal (nurse) Referral: changing a saved \"No\" with a reason to \"Yes\" for a facility and saving stores the referral with no reason for not referring to that facility." <|
            forEachPlace "exam saved No with a reason, changed to Yes: the record holds the referral and no reason"
                (\place ->
                    referralSavedBy examPart (examNotReferred place) (placeYes examPart place)
                        |> storedAnswerFor place
                        |> Expect.equal (referredAnswer place)
                )
                ++ forEachPlace "exam saved No with a reason, read back after a reload, changed to Yes: no reason is stored"
                    (\place ->
                        referralSavedBy examPart (referralAfterReload (examNotReferred place)) (placeYes examPart place)
                            |> storedReasonFor place
                            |> Expect.equal Nothing
                    )
                ++ [ test "hospital: record saved before the part answering the hospital was stored, No with a reason, changed to Yes at the exam: no reason is stored" <|
                        \_ ->
                            referralSavedBy examPart (legacyHospitalNotReferred NoAmbulance) (placeYes examPart hospitalPlace)
                                |> storedAnswerFor hospitalPlace
                                |> Expect.equal (referredAnswer hospitalPlace)
                   , test "mental health specialist: changed from No to Yes with the form not handed and not accompanied: no reason is stored" <|
                        \_ ->
                            referralSavedBy examPart
                                (examNotReferred mentalHealthSpecialistPlace)
                                [ \_ -> examPart.setBool mentalHealthSpecialistPlace.setReferred True
                                , \_ -> examPart.setBool mentalHealthSpecialistPlace.setFormHanded False
                                , \_ -> examPart.setBool (\value form -> { form | accompanyToMentalHealthSpecialist = Just value }) False
                                ]
                                |> storedAnswerFor mentalHealthSpecialistPlace
                                |> Expect.equal { referred = True, formHanded = False, accompanied = False, reason = Nothing }
                   ]
        , describe "Prenatal (nurse) Referral: other facilities' answers are unchanged. Each test checks only the places left alone; the changed one is checked above." <|
            List.map
                (\changed ->
                    test (changed.name ++ " changed on an exam record answering every place: every other place keeps its answer") <|
                        \_ ->
                            let
                                after =
                                    if storesSign changed.referredSign examAllPlaces then
                                        referralSavedBy examPart examAllPlaces (placeNo examPart changed ClientUnableToAffordFees)

                                    else
                                        referralSavedBy examPart examAllPlaces (placeYes examPart changed)
                            in
                            allPlaces
                                |> List.filter (\place -> place.facility /= changed.facility)
                                |> List.map (\place -> ( place.name, storedAnswerFor place after ))
                                |> Expect.equal
                                    (allPlaces
                                        |> List.filter (\place -> place.facility /= changed.facility)
                                        |> List.map (\place -> ( place.name, storedAnswerFor place examAllPlaces ))
                                    )
                )
                allPlaces
                ++ [ test "precondition: the exam record answering every place stores each answer given" <|
                        \_ ->
                            List.map (\place -> storedAnswerFor place examAllPlaces) allPlaces
                                |> Expect.equal
                                    [ notReferredAnswer ClientRefused
                                    , referredAnswer mentalHealthSpecialistPlace
                                    , notReferredAnswer NoAmbulance
                                    , referredAnswer ncdProgramPlace
                                    , referredAnswer ultrasoundPlace
                                    ]
                   ]
        , describe "Prenatal (nurse) Referral: changing a saved \"Yes\" to \"No\" for a facility opens \"Why not?\" unanswered, and the saved record says neither \"referral form handed\" nor \"accompanied\" for that facility." <|
            forEachPlace "exam saved Yes, changed to No: \"Why not?\" opens unanswered"
                (\place ->
                    referralShownAfter examPart (examReferred place) [ \_ -> examPart.setBool place.setReferred False ]
                        |> shownReasonFor place
                        |> Expect.equal Nothing
                )
                ++ forEachPlace "record from an earlier release holding Yes and a stale reason, changed to No: \"Why not?\" opens unanswered"
                    (\place ->
                        referralShownAfter examPart (referredWithStaleReason place) [ \_ -> examPart.setBool place.setReferred False ]
                            |> shownReasonFor place
                            |> Expect.equal Nothing
                    )
                ++ forEachPlace "exam saved Yes, changed to No with a reason: the record holds neither form handed nor accompanied, only the reason"
                    (\place ->
                        referralSavedBy examPart (examReferred place) (placeNo examPart place NoAmbulance)
                            |> storedAnswerFor place
                            |> Expect.equal (notReferredAnswer NoAmbulance)
                    )
                ++ forEachPlace "exam saved Yes, read back after a reload, changed to No with a reason: neither form handed nor accompanied is stored"
                    (\place ->
                        referralSavedBy examPart (referralAfterReload (examReferred place)) (placeNo examPart place NoAmbulance)
                            |> storedAnswerFor place
                            |> Expect.equal (notReferredAnswer NoAmbulance)
                    )
                ++ [ test "hospital: record saved before the part answering the hospital was stored, Yes, changed to No at the exam: no handed-form answer is stored" <|
                        \_ ->
                            referralSavedBy examPart legacyHospitalReferred (placeNo examPart hospitalPlace NoAmbulance)
                                |> storedAnswerFor hospitalPlace
                                |> Expect.equal (notReferredAnswer NoAmbulance)
                   , test "NCD program: on the exam record answering every place, the referred NCD program changed to No: the record holds neither form handed nor accompanied for it" <|
                        \_ ->
                            referralSavedBy examPart examAllPlaces (placeNo examPart ncdProgramPlace ClientAlreadyInCare)
                                |> storedAnswerFor ncdProgramPlace
                                |> Expect.equal (notReferredAnswer ClientAlreadyInCare)
                   ]
        , describe "Prenatal (nurse) Referral: the same holds for the Referral asked in the lab results part." <|
            List.map
                (\( name, saved ) ->
                    test ("lab results, hospital, " ++ name ++ ": changed to Yes, the record holds the referral and no hospital reason") <|
                        \_ ->
                            referralSavedBy labResultsPart saved (placeYes labResultsPart hospitalPlace)
                                |> storedAnswerFor hospitalPlace
                                |> Expect.equal (referredAnswer hospitalPlace)
                )
                labResultsHospitalNoRecords
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, hospital, " ++ name ++ ": changed to No, \"Why not?\" opens unanswered") <|
                            \_ ->
                                referralShownAfter labResultsPart saved [ \_ -> labResultsPart.setBool hospitalPlace.setReferred False ]
                                    |> shownReasonFor hospitalPlace
                                    |> Expect.equal Nothing
                    )
                    labResultsHospitalYesRecords
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, hospital, " ++ name ++ ": changed to No with a reason, the record holds no handed-form answer, only the reason") <|
                            \_ ->
                                referralSavedBy labResultsPart saved (placeNo labResultsPart hospitalPlace ClientUnableToAffordFees)
                                    |> storedAnswerFor hospitalPlace
                                    |> Expect.equal (notReferredAnswer ClientUnableToAffordFees)
                    )
                    labResultsHospitalYesRecords
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, hospital, " ++ name ++ ": answered No with a reason, then Yes, and saved: the record holds the referral and no hospital reason") <|
                            \_ ->
                                referralSavedBy labResultsPart
                                    saved
                                    (placeNo labResultsPart hospitalPlace NoAmbulance ++ placeYes labResultsPart hospitalPlace)
                                    |> storedAnswerFor hospitalPlace
                                    |> Expect.equal (referredAnswer hospitalPlace)
                    )
                    ([ ( "exam did not refer", examNotReferred hospitalPlace )
                     , ( "exam referred", examReferred hospitalPlace )
                     ]
                        ++ labResultsHospitalNoRecords
                        ++ labResultsHospitalYesRecords
                    )
                ++ [ test "lab results, on the exam record answering every place, hospital not referred there and then changed to Yes: every other place keeps the exam's answer" <|
                        \_ ->
                            referralSavedBy labResultsPart (labResultsHospitalNotReferred examAllPlaces) (placeYes labResultsPart hospitalPlace)
                                |> (\after ->
                                        List.map (\place -> storedAnswerFor place after) (List.drop 1 allPlaces)
                                   )
                                |> Expect.equal (List.map (\place -> storedAnswerFor place examAllPlaces) (List.drop 1 allPlaces))
                   ]
        , describe "Prenatal (nurse) Referral: a saved form reopened and saved without changes keeps all its answers as before." <|
            let
                records =
                    List.concatMap
                        (\place ->
                            [ ( "exam referred to " ++ place.name, examReferred place )
                            , ( "exam did not refer to " ++ place.name ++ ", with a reason", examNotReferred place )
                            ]
                        )
                        allPlaces
                        ++ [ ( "exam answering every place", examAllPlaces )
                           , ( "exam answering every place, read back after a reload", referralAfterReload examAllPlaces )
                           , ( "record saved before the part answering the hospital was stored, hospital referred", legacyHospitalReferred )
                           , ( "record saved before the part answering the hospital was stored, hospital not referred", legacyHospitalNotReferred NoAmbulance )
                           ]
                        ++ labResultsHospitalNoRecords
                        ++ labResultsHospitalYesRecords
                        ++ [ ( "exam answering every place, lab results did not refer to hospital", labResultsHospitalNotReferred examAllPlaces ) ]
            in
            List.map
                (\( name, saved ) ->
                    test ("exam, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                        \_ ->
                            examPart.save saved emptyReferralForm
                                |> sameReferralRecord saved
                                |> Expect.equal True
                )
                records
                ++ List.map
                    (\( name, saved ) ->
                        test ("lab results, " ++ name ++ ": saved again unchanged, the record holds the same answers") <|
                            \_ ->
                                labResultsPart.save saved emptyReferralForm
                                    |> sameReferralRecord saved
                                    |> Expect.equal True
                    )
                    records
                ++ [ test "precondition: a hospital referral given by lab results is marked differently from one given at the exam" <|
                        \_ ->
                            hospitalReferralPhaseOf labResultsReferredWithStaleReason
                                |> Expect.notEqual (hospitalReferralPhaseOf (examReferred hospitalPlace))
                   , test "exam, record from an earlier release with the hospital referred by lab results and a stale hospital reason: saved again unchanged, the hospital answer stays marked as given by lab results" <|
                        \_ ->
                            examPart.save labResultsReferredWithStaleReason emptyReferralForm
                                |> hospitalReferralPhaseOf
                                |> Expect.equal (hospitalReferralPhaseOf labResultsReferredWithStaleReason)
                   ]
        ]


{-| A hospital referral given by lab results, on a record from an earlier
release that also kept a reason for not referring to the hospital.
-}
labResultsReferredWithStaleReason : Maybe PrenatalReferralValue
labResultsReferredWithStaleReason =
    labResultsHospitalReferred Nothing
        |> Maybe.map (\value -> { value | facilityNonReferralReasons = Just (EverySet.singleton (NonReferralReasonHospital ClientRefused)) })


hospitalReferralPhaseOf : Maybe PrenatalReferralValue -> Maybe PhaseRecorded
hospitalReferralPhaseOf =
    Maybe.andThen .hospitalReferralPhase



-- The CHW's Send to health centre: "referred to the health centre?", then
-- "referral form handed" and "accompanied" for Yes, or the reason for not
-- sending for No. Taps are the ones the CHW form sends.


setReferToHealthCenter : Bool -> ReferralForm -> ReferralForm
setReferToHealthCenter value form =
    { form | referToHealthCenter = Just value, reasonForNotSendingToHC = Nothing }


setHandReferralForm : Bool -> ReferralForm -> ReferralForm
setHandReferralForm value form =
    { form | handReferralForm = Just value }


setAccompanyToHealthCenter : Bool -> ReferralForm -> ReferralForm
setAccompanyToHealthCenter value form =
    { form | accompanyToHealthCenter = Just value }


healthCenterYes : List (ReferralForm -> Initial.Msg)
healthCenterYes =
    [ \_ -> Initial.SetReferralBoolInput setReferToHealthCenter True
    , \_ -> Initial.SetReferralBoolInput setHandReferralForm True
    , \_ -> Initial.SetReferralBoolInput setAccompanyToHealthCenter True
    ]


healthCenterNo : ReasonForNonReferral -> List (ReferralForm -> Initial.Msg)
healthCenterNo reason =
    [ \_ -> Initial.SetReferralBoolInput setReferToHealthCenter False
    , \_ -> Initial.SetHealthCenterNonReferralReason reason
    ]


{-| What the record stores for the health centre: referred, form handed,
accompanied, and the reason for not sending. A stored "no reason" value reads
as no reason.
-}
storedHealthCenterAnswer : Maybe PrenatalReferralValue -> PlaceAnswer
storedHealthCenterAnswer stored =
    let
        hasSign sign =
            Maybe.andThen .sendToHCSigns stored
                |> Maybe.map (EverySet.member sign)
                |> Maybe.withDefault False
    in
    { referred = hasSign ReferToHealthCenter
    , formHanded = hasSign HandReferrerForm
    , accompanied = hasSign PrenatalAccompanyToHC
    , reason =
        Maybe.andThen .reasonForNotSendingToHC stored
            |> Maybe.Extra.filter (\reason -> reason /= NoReasonForNonReferral)
    }


healthCenterSentAnswer : PlaceAnswer
healthCenterSentAnswer =
    { referred = True, formHanded = True, accompanied = True, reason = Nothing }


chwNotSent : Maybe PrenatalReferralValue
chwNotSent =
    referralSavedBy examPart Nothing (healthCenterNo ClientRefused)


chwSent : Maybe PrenatalReferralValue
chwSent =
    referralSavedBy examPart Nothing healthCenterYes


changedSendToHealthCenterTest : Test
changedSendToHealthCenterTest =
    describe "Prenatal CHW Send to health centre: changing a saved \"No\" with a reason to \"Yes\" saves no reason; changing a saved \"Yes\" to \"No\" asks for the reason and saves neither \"referral form handed\" nor \"accompanied\"."
        [ test "precondition: saved No with a reason stores the reason" <|
            \_ ->
                storedHealthCenterAnswer chwNotSent
                    |> Expect.equal (notReferredAnswer ClientRefused)
        , test "saved No with a reason, changed to Yes: the record holds the referral, form handed, accompanied, and no reason" <|
            \_ ->
                referralSavedBy examPart chwNotSent healthCenterYes
                    |> storedHealthCenterAnswer
                    |> Expect.equal healthCenterSentAnswer
        , test "saved No with a reason, read back after a reload, changed to Yes: no reason is stored" <|
            \_ ->
                referralSavedBy examPart (referralAfterReload chwNotSent) healthCenterYes
                    |> storedHealthCenterAnswer
                    |> Expect.equal healthCenterSentAnswer
        , test "saved No with a reason, changed to Yes with the form not handed and not accompanied: no reason is stored" <|
            \_ ->
                referralSavedBy examPart
                    chwNotSent
                    [ \_ -> Initial.SetReferralBoolInput setReferToHealthCenter True
                    , \_ -> Initial.SetReferralBoolInput setHandReferralForm False
                    , \_ -> Initial.SetReferralBoolInput setAccompanyToHealthCenter False
                    ]
                    |> storedHealthCenterAnswer
                    |> Expect.equal { referred = True, formHanded = False, accompanied = False, reason = Nothing }
        , test "saved Yes, changed to No: the reason question opens unanswered" <|
            \_ ->
                referralShownAfter examPart chwSent [ \_ -> Initial.SetReferralBoolInput setReferToHealthCenter False ]
                    |> .reasonForNotSendingToHC
                    |> Expect.equal Nothing
        , test "saved Yes, changed to No with a reason: the record holds neither form handed nor accompanied, only the reason" <|
            \_ ->
                referralSavedBy examPart chwSent (healthCenterNo NoAmbulance)
                    |> storedHealthCenterAnswer
                    |> Expect.equal (notReferredAnswer NoAmbulance)
        , test "saved Yes, read back after a reload, changed to No with a reason: neither form handed nor accompanied is stored" <|
            \_ ->
                referralSavedBy examPart (referralAfterReload chwSent) (healthCenterNo NoAmbulance)
                    |> storedHealthCenterAnswer
                    |> Expect.equal (notReferredAnswer NoAmbulance)
        , describe "Prenatal CHW Send to health centre: a saved form reopened and saved without changes keeps all its answers as before." <|
            List.map
                (\( name, saved ) ->
                    test (name ++ ": saved again unchanged, the record holds the same answers") <|
                        \_ ->
                            examPart.save saved emptyReferralForm
                                |> sameReferralRecord saved
                                |> Expect.equal True
                )
                [ ( "sent with form and accompanied", chwSent )
                , ( "not sent, with a reason", chwNotSent )
                , ( "sent without the form, not accompanied"
                  , referralSavedBy examPart
                        Nothing
                        [ \_ -> Initial.SetReferralBoolInput setReferToHealthCenter True
                        , \_ -> Initial.SetReferralBoolInput setHandReferralForm False
                        , \_ -> Initial.SetReferralBoolInput setAccompanyToHealthCenter False
                        ]
                  )
                , ( "not sent, read back after a reload", referralAfterReload chwNotSent )
                ]
        ]

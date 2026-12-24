module Pages.Dashboard.Test exposing (all)

import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessEncounter.Model exposing (emptyAcuteIllnessEncounter)
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..), AcuteIllnessEncounterType(..))
import Backend.Dashboard.Decoder exposing (decodeDashboardStatsRaw, decodePrenatalDataItem)
import Backend.Dashboard.Encoder exposing (encodeDashboardStatsRaw)
import Backend.Dashboard.Model exposing (CaseManagement, CaseNutrition, ChildScoreboardDataItem, ChildScoreboardEncounterDataItem, ChildrenBeneficiariesStats, DashboardStats, DashboardStatsRaw, NutritionStatus(..), NutritionValue, ParticipantStats, PersonIdentifier, PrenatalDataItem, PrenatalEncounterDataItem, ProgramType(..), SPVDataItem, SPVEncounterDataItem, TotalBeneficiaries, emptyTotalBeneficiaries)
import Backend.Entities exposing (AcuteIllnessEncounterId, IndividualEncounterParticipantId, PersonId, PrenatalEncounterId, VillageId)
import Backend.HomeVisitEncounter.Model exposing (emptyHomeVisitEncounter)
import Backend.IndividualEncounterParticipant.Model exposing (DeliveryLocation(..), IndividualEncounterParticipantOutcome(..), IndividualEncounterType(..), PregnancyOutcome(..), emptyIndividualEncounterParticipant)
import Backend.Measurement.Model exposing (AcuteIllnessFollowUpValue, DangerSign(..), FollowUpMeasurements, FollowUpOption(..), Gender(..), Measurement, NutritionFollowUpValue, PrenatalAssesment(..), PrenatalFollowUpValue, ReferToFacilitySign(..), SendToHCSign(..))
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounterType(..), emptyPrenatalEncounter)
import Backend.WellChildEncounter.Model exposing (EncounterWarning(..), WellChildEncounterType(..))
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import Json.Decode
import Json.Encode
import Pages.Dashboard.Fetch exposing (fetch)
import Pages.Dashboard.Model exposing (ECDStatus(..), FilterGender(..), FilterPeriod(..), FilterProgramType(..), MalnorishedNutritionData, emptyModel)
import Pages.Dashboard.Utils exposing (caseManagementMergeDuplicates, countChildrenSeenForSelectedMonth, countCurrentlyPregnantForSelectedMonth, countCurrentlyPregnantWithDangerSignsForSelectedMonth, countHospitalReferralsForSelectedMonth, countImmunizationStatuses, dataItemMergeDuplicates, filterStatsWithinPeriod, generateAssembledData, generateBeneficiariesTableFigures, generateTotalBeneficiariesMonthlyDuringPastYear, getAcuteIllnessFollowUpsBreakdownByDiagnosis, getFollowUpsTotals, previousThreeMonthsNewestFirst, resolveDayAfterSelectedDate, resolveECDStatus)
import RemoteData
import Restful.Endpoint exposing (EntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures exposing (testPerson)
import Time



-- FIXTURES


emptyCaseNutrition : CaseNutrition
emptyCaseNutrition =
    { stunting = Dict.empty
    , underweight = Dict.empty
    , wasting = Dict.empty
    , muac = Dict.empty
    , nutritionSigns = Dict.empty
    }


nutritionValue : NutritionValue
nutritionValue =
    { class = Moderate, value = "1.0" }


{-| A case-management record for person `identifier`, holding a single stunting
measurement for the given `month`.
-}
caseWithStuntingMonth : Int -> Int -> CaseManagement
caseWithStuntingMonth identifier month =
    { identifier = identifier
    , birthDate = Date.fromCalendarDate 2018 Time.Jan 1
    , gender = Female
    , nutrition = { emptyCaseNutrition | stunting = Dict.singleton month nutritionValue }
    }


caseManagementMergeDuplicatesTest : Test
caseManagementMergeDuplicatesTest =
    describe "caseManagementMergeDuplicates"
        [ test "merging two records for the SAME person keeps BOTH persons' nutrition months" <|
            \_ ->
                -- The same child enrolled across programs appears as two records
                -- sharing one identifier, each carrying different months of
                -- nutrition data. The merge must combine them, not discard one.
                let
                    merged =
                        caseManagementMergeDuplicates
                            [ caseWithStuntingMonth 1 1
                            , caseWithStuntingMonth 1 2
                            ]
                in
                case merged of
                    [ person ] ->
                        Dict.keys person.nutrition.stunting
                            |> List.sort
                            |> Expect.equal [ 1, 2 ]

                    _ ->
                        Expect.fail "expected the two same-identifier records to merge into exactly one"
        , test "records with DIFFERENT identifiers are not merged" <|
            \_ ->
                caseManagementMergeDuplicates
                    [ caseWithStuntingMonth 1 1
                    , caseWithStuntingMonth 2 3
                    ]
                    |> List.length
                    |> Expect.equal 2
        ]


generatedOn : NominalDate
generatedOn =
    Date.fromCalendarDate 2026 Time.Jul 15


statsWithGenerationDate : DashboardStatsRaw
statsWithGenerationDate =
    { caseManagement = { thisYear = Dict.empty, lastYear = Dict.empty }
    , childrenBeneficiaries = Dict.empty
    , completedPrograms = []
    , familyPlanning = []
    , missedSessions = []
    , totalEncounters = { global = Dict.empty, villages = Dict.empty }
    , acuteIllnessData = []
    , prenatalData = []
    , ncdData = []
    , pmtctData = []
    , spvData = []
    , childScoreboardData = []
    , nutritionIndividualData = []
    , nutritionGroupData = []
    , groupEducationData = Dict.empty
    , villagesWithResidents = Dict.empty
    , patientsDetails = Dict.empty
    , timestamp = "15-07-2026, 09:49"
    , statsGeneratedDate = Just generatedOn
    , cacheHash = "hash"
    }


statsStorageRoundTripTest : Test
statsStorageRoundTripTest =
    describe "encodeDashboardStatsRaw"
        [ test "keeps the generation date, which the monthly figures are read against" <|
            \_ ->
                -- Downloaded statistics are re-encoded through this function
                -- before being stored, and decoded again on the next start. A
                -- field the encoder drops is gone from then on.
                statsWithGenerationDate
                    |> encodeDashboardStatsRaw
                    |> Json.Encode.object
                    |> Json.Decode.decodeValue decodeDashboardStatsRaw
                    |> Result.map .statsGeneratedDate
                    |> Expect.equal (Ok (Just generatedOn))
        ]


{-| A nurse (`PediatricCare`) encounter on `startDate`, carrying `warnings`.
-}
spvEncounterOn : NominalDate -> List EncounterWarning -> SPVEncounterDataItem
spvEncounterOn startDate warnings =
    { startDate = startDate
    , encounterType = PediatricCare
    , warnings = EverySet.fromList warnings
    , zscoreStunting = Nothing
    , zscoreUnderweight = Nothing
    , zscoreWasting = Nothing
    , muac = Nothing
    , nutritionSigns = EverySet.empty
    , bcgImminizationDates = EverySet.empty
    , opvImminizationDates = EverySet.empty
    , dtpImminizationDates = EverySet.empty
    , dtpStandaloneImminizationDates = EverySet.empty
    , pcv13ImminizationDates = EverySet.empty
    , rotarixImminizationDates = EverySet.empty
    , ipvImminizationDates = EverySet.empty
    , mrImminizationDates = EverySet.empty
    , hpvImminizationDates = EverySet.empty
    }


spvEncounter : Int -> List EncounterWarning -> SPVEncounterDataItem
spvEncounter dayOfJuly =
    spvEncounterOn (Date.fromCalendarDate 2026 Time.Jul dayOfJuly)


{-| One well-child individual participant for the child with `identifier`. The
same child can hold more than one, which is why the identifier is a parameter.
-}
day : Int -> NominalDate
day n =
    Date.fromCalendarDate 2026 Time.Jul n


childSeenAt : PersonIdentifier -> List SPVEncounterDataItem -> SPVDataItem
childSeenAt identifier encounters =
    { identifier = identifier
    , created = Date.fromCalendarDate 2026 Time.Jan 1
    , birthDate = Date.fromCalendarDate 2025 Time.Jan 1
    , gender = Female
    , encounters = encounters
    }


resolveECDStatusTest : Test
resolveECDStatusTest =
    let
        endOfJuly =
            Date.fromCalendarDate 2026 Time.Jul 31

        resolve =
            childSeenAt 1 >> resolveECDStatus endOfJuly
    in
    describe "resolveECDStatus"
        [ test "a child whose latest verdict is on track is on track" <|
            \_ ->
                resolve [ spvEncounter 10 [ NoECDMilstoneWarning ] ]
                    |> Expect.equal (Just ECDOnTrack)
        , test "a child whose latest verdict is behind is behind" <|
            \_ ->
                resolve [ spvEncounter 10 [ WarningECDMilestoneBehind ] ]
                    |> Expect.equal (Just ECDBehind)
        , test "a child seen but never assessed is not assessed, not behind" <|
            \_ ->
                -- The ECD activity is only offered while milestones are still
                -- outstanding, so a child who has completed them all - or was
                -- seen for something else entirely - carries no ECD verdict.
                -- Counting that as behind is what this report used to do.
                resolve [ spvEncounter 10 [ NoEncounterWarnings ] ]
                    |> Expect.equal (Just ECDNotAssessed)
        , test "a later encounter with no verdict does not erase the verdict before it" <|
            \_ ->
                resolve
                    [ spvEncounter 10 [ NoECDMilstoneWarning ]
                    , spvEncounter 20 [ NoHeadCircumferenceWarning ]
                    ]
                    |> Expect.equal (Just ECDOnTrack)
        , test "the most recent verdict wins" <|
            \_ ->
                resolve
                    [ spvEncounter 10 [ NoECDMilstoneWarning ]
                    , spvEncounter 20 [ WarningECDMilestoneReferToSpecialist ]
                    ]
                    |> Expect.equal (Just ECDBehind)
        , test "encounters after the selected month are not read" <|
            \_ ->
                resolve
                    [ spvEncounter 10 [ NoECDMilstoneWarning ]
                    , spvEncounterOn (Date.fromCalendarDate 2026 Time.Aug 5) [ WarningECDMilestoneBehind ]
                    ]
                    |> Expect.equal (Just ECDOnTrack)
        , test "a child with no nurse encounter is not part of the report at all" <|
            \_ ->
                let
                    nurseEncounter =
                        spvEncounter 10 [ NoECDMilstoneWarning ]
                in
                resolve [ { nurseEncounter | encounterType = NewbornExam } ]
                    |> Expect.equal Nothing
        ]


countChildrenSeenForSelectedMonthTest : Test
countChildrenSeenForSelectedMonthTest =
    let
        endOfJuly =
            Date.fromCalendarDate 2026 Time.Jul 31

        count =
            countChildrenSeenForSelectedMonth endOfJuly
    in
    describe "countChildrenSeenForSelectedMonth"
        [ test "a child seen twice in the month counts once" <|
            \_ ->
                count
                    [ childSeenAt 1
                        [ spvEncounter 3 [ NoECDMilstoneWarning ]
                        , spvEncounter 24 [ NoECDMilstoneWarning ]
                        ]
                    ]
                    |> Expect.equal 1
        , test "two children seen count twice" <|
            \_ ->
                count
                    [ childSeenAt 1 [ spvEncounter 3 [ NoECDMilstoneWarning ] ]
                    , childSeenAt 2 [ spvEncounter 24 [ NoECDMilstoneWarning ] ]
                    ]
                    |> Expect.equal 2
        , test "one child holding two participants counts once" <|
            \_ ->
                -- An item is an individual participant, not a child, and the
                -- same child can hold more than one.
                count
                    [ childSeenAt 1 [ spvEncounter 3 [ NoECDMilstoneWarning ] ]
                    , childSeenAt 1 [ spvEncounter 24 [ NoECDMilstoneWarning ] ]
                    ]
                    |> Expect.equal 1
        , test "a child seen only in another month is not counted" <|
            \_ ->
                count
                    [ childSeenAt 1
                        [ spvEncounterOn (Date.fromCalendarDate 2026 Time.Jun 20) [ NoECDMilstoneWarning ] ]
                    ]
                    |> Expect.equal 0
        , test "a child seen only by a CHW is not counted" <|
            \_ ->
                let
                    nurseEncounter =
                        spvEncounter 10 [ NoECDMilstoneWarning ]
                in
                count [ childSeenAt 1 [ { nurseEncounter | encounterType = NewbornExam } ] ]
                    |> Expect.equal 0
        ]


{-| The doses due at birth: BCG and the first OPV. With both given on `date`,
nothing is due until the age of 6 weeks.
-}
withBirthDosesOn : NominalDate -> SPVEncounterDataItem
withBirthDosesOn date =
    let
        encounter =
            spvEncounterOn date []
    in
    { encounter
        | bcgImminizationDates = EverySet.singleton date
        , opvImminizationDates = EverySet.singleton date
    }


scoreboardEncounterOn : NominalDate -> ChildScoreboardEncounterDataItem
scoreboardEncounterOn startDate =
    { startDate = startDate
    , bcgImminizationDates = EverySet.empty
    , opvImminizationDates = EverySet.empty
    , dtpImminizationDates = EverySet.empty
    , dtpStandaloneImminizationDates = EverySet.empty
    , pcv13ImminizationDates = EverySet.empty
    , rotarixImminizationDates = EverySet.empty
    , ipvImminizationDates = EverySet.empty
    , mrImminizationDates = EverySet.empty
    }


scoreboardBirthDosesOn : NominalDate -> ChildScoreboardEncounterDataItem
scoreboardBirthDosesOn date =
    let
        encounter =
            scoreboardEncounterOn date
    in
    { encounter
        | bcgImminizationDates = EverySet.singleton date
        , opvImminizationDates = EverySet.singleton date
    }


wellChildBornOn : NominalDate -> PersonIdentifier -> List SPVEncounterDataItem -> SPVDataItem
wellChildBornOn birthDate identifier encounters =
    { identifier = identifier
    , created = birthDate
    , birthDate = birthDate
    , gender = Female
    , encounters = encounters
    }


scoreboardChildBornOn : NominalDate -> PersonIdentifier -> List ChildScoreboardEncounterDataItem -> ChildScoreboardDataItem
scoreboardChildBornOn birthDate identifier encounters =
    { identifier = identifier
    , created = birthDate
    , birthDate = birthDate
    , gender = Female
    , encounters = encounters
    }


{-| The past month selected throughout is June 2026, whose last day is the 30th.
-}
countImmunizationStatusesTest : Test
countImmunizationStatusesTest =
    let
        lastDayOfJune =
            Date.fromCalendarDate 2026 Time.Jun 30

        firstDayOfJuly =
            Date.fromCalendarDate 2026 Time.Jul 1

        inSeptember =
            Date.fromCalendarDate 2026 Time.Sep 10

        inJune =
            Date.fromCalendarDate 2026 Time.Jun 10

        countAt =
            countImmunizationStatuses SiteRwanda

        countForJune =
            countAt lastDayOfJune

        nobody =
            { onTrack = 0, behind = 0 }

        oneOnTrack =
            { onTrack = 1, behind = 0 }

        oneBehind =
            { onTrack = 0, behind = 1 }
    in
    describe "countImmunizationStatuses"
        [ test "for a past month, only children born on or before the last day of that month are counted" <|
            \_ ->
                -- 1 and 2 were born by the end of June; 3 to 6 were not.
                countForJune
                    [ wellChildBornOn inJune 1 [ withBirthDosesOn inJune ]
                    , wellChildBornOn inJune 2 []
                    , wellChildBornOn firstDayOfJuly 3 [ withBirthDosesOn firstDayOfJuly ]
                    , wellChildBornOn inSeptember 4 []
                    ]
                    [ scoreboardChildBornOn firstDayOfJuly 5 []
                    , scoreboardChildBornOn inSeptember 6 [ scoreboardBirthDosesOn inSeptember ]
                    ]
                    |> Expect.equal { onTrack = 1, behind = 1 }
        , test "a child born on the last day of the selected month is counted" <|
            \_ ->
                countForJune [ wellChildBornOn lastDayOfJune 1 [ withBirthDosesOn lastDayOfJune ] ] []
                    |> Expect.equal oneOnTrack
        , test "a child born on the last day of the selected month without birth doses is counted as behind" <|
            \_ ->
                countForJune [ wellChildBornOn lastDayOfJune 1 [] ] []
                    |> Expect.equal oneBehind
        , test "a child known only from the scoreboard, born on the last day of the selected month, is counted" <|
            \_ ->
                countForJune [] [ scoreboardChildBornOn lastDayOfJune 1 [ scoreboardBirthDosesOn lastDayOfJune ] ]
                    |> Expect.equal oneOnTrack
        , test "a child born on the day after the selected month is not counted" <|
            \_ ->
                countForJune [ wellChildBornOn firstDayOfJuly 1 [ withBirthDosesOn firstDayOfJuly ] ] []
                    |> Expect.equal nobody
        , test "a child born on the first day of the next year is not counted for December" <|
            \_ ->
                countAt (Date.fromCalendarDate 2025 Time.Dec 31)
                    [ wellChildBornOn (Date.fromCalendarDate 2026 Time.Jan 1) 1 [] ]
                    []
                    |> Expect.equal nobody
        , test "a child born later is in neither On Track nor Behind, without any encounter" <|
            \_ ->
                countForJune [ wellChildBornOn inSeptember 1 [] ] []
                    |> Expect.equal nobody
        , test "a child born later is in neither On Track nor Behind, when vaccinated since" <|
            \_ ->
                countForJune [ wellChildBornOn inSeptember 1 [ withBirthDosesOn inSeptember ] ] []
                    |> Expect.equal nobody
        , test "a child born later and known only from the scoreboard is in neither On Track nor Behind" <|
            \_ ->
                countForJune [] [ scoreboardChildBornOn inSeptember 1 [ scoreboardBirthDosesOn inSeptember ] ]
                    |> Expect.equal nobody
        , test "a child born later and present in both lists is in neither On Track nor Behind" <|
            \_ ->
                countForJune
                    [ wellChildBornOn inSeptember 1 [ withBirthDosesOn inSeptember ] ]
                    [ scoreboardChildBornOn inSeptember 1 [ scoreboardEncounterOn inSeptember ] ]
                    |> Expect.equal nobody
        , test "a boy born later is in neither On Track nor Behind" <|
            \_ ->
                -- Boys have no HPV vaccine, so their schedule differs.
                let
                    child =
                        wellChildBornOn inSeptember 1 []
                in
                countForJune [ { child | gender = Male } ] []
                    |> Expect.equal nobody
        , test "a child born later is in neither On Track nor Behind at the Burundi site" <|
            \_ ->
                countImmunizationStatuses SiteBurundi lastDayOfJune [ wellChildBornOn inSeptember 1 [] ] []
                    |> Expect.equal nobody
        , test "a child born by then with every due dose is On Track" <|
            \_ ->
                countForJune [ wellChildBornOn inJune 1 [ withBirthDosesOn inJune ] ] []
                    |> Expect.equal oneOnTrack
        , test "a child born by then with a due dose missing is Behind" <|
            \_ ->
                countForJune [ wellChildBornOn inJune 1 [] ] []
                    |> Expect.equal oneBehind
        , test "a child born by then whose due doses were given only after the month is Behind" <|
            \_ ->
                countForJune [ wellChildBornOn inJune 1 [ withBirthDosesOn firstDayOfJuly ] ] []
                    |> Expect.equal oneBehind
        , test "a child born by then and present in both lists counts once, with the doses of both" <|
            \_ ->
                -- The well-child item carries no doses; the scoreboard has them.
                countForJune
                    [ wellChildBornOn inJune 1 [] ]
                    [ scoreboardChildBornOn inJune 1 [ scoreboardBirthDosesOn inJune ] ]
                    |> Expect.equal oneOnTrack
        , test "children born by then are On Track or Behind at the Burundi site" <|
            \_ ->
                countImmunizationStatuses SiteBurundi
                    lastDayOfJune
                    [ wellChildBornOn inJune 1 [ withBirthDosesOn inJune ]
                    , wellChildBornOn inJune 2 []
                    ]
                    []
                    |> Expect.equal { onTrack = 1, behind = 1 }
        , test "the current month's chart counts every child born up to today" <|
            \_ ->
                -- For the current month the date is today, 15 July, and not
                -- the last day of July. 2 and 3 were born today.
                countAt generatedOn
                    [ wellChildBornOn inJune 1 [ withBirthDosesOn inJune ]
                    , wellChildBornOn generatedOn 2 [ withBirthDosesOn generatedOn ]
                    ]
                    [ scoreboardChildBornOn generatedOn 3 [] ]
                    |> Expect.equal { onTrack = 2, behind = 1 }
        , test "a child left out for a past month is counted once the month of birth is selected" <|
            \_ ->
                let
                    children =
                        [ wellChildBornOn firstDayOfJuly 1 [ withBirthDosesOn firstDayOfJuly ] ]
                in
                ( countForJune children [], countAt (Date.fromCalendarDate 2026 Time.Jul 31) children [] )
                    |> Expect.equal ( nobody, oneOnTrack )
        , test "no children give an empty chart" <|
            \_ ->
                countForJune [] []
                    |> Expect.equal nobody
        , test "the ECD chart does not depend on the birth date" <|
            \_ ->
                -- A birth date after the visit is a data entry mistake. The ECD
                -- chart goes by the visit alone.
                wellChildBornOn inSeptember 1 [ spvEncounterOn inJune [ NoECDMilstoneWarning ] ]
                    |> resolveECDStatus lastDayOfJune
                    |> Expect.equal (Just ECDOnTrack)
        , test "Number of Children Seen does not depend on the birth date" <|
            \_ ->
                [ wellChildBornOn inSeptember 1 [ spvEncounterOn inJune [] ]
                , wellChildBornOn inJune 2 [ spvEncounterOn inJune [] ]
                ]
                    |> countChildrenSeenForSelectedMonth lastDayOfJune
                    |> Expect.equal 2
        ]


{-| A pregnancy registered on `created`, still open, expected to conclude well
after the month being reported on, with a single nurse encounter.
-}
openPregnancyRegisteredOn : NominalDate -> PrenatalDataItem
openPregnancyRegisteredOn created =
    { identifier = 1
    , created = created
    , expectedDateConcluded = Just (Date.fromCalendarDate 2026 Time.Dec 1)
    , dateConcluded = Nothing
    , outcome = Nothing
    , deliveryLocation = Nothing
    , encounters = [ prenatalEncounterOn (Date.fromCalendarDate 2026 Time.Apr 1) ]
    }


prenatalEncounterOn : NominalDate -> PrenatalEncounterDataItem
prenatalEncounterOn startDate =
    { startDate = startDate
    , encounterType = NurseEncounter
    , dangerSigns = EverySet.empty
    , diagnoses = EverySet.empty
    , muac = Nothing
    , sendToHCSigns = EverySet.empty
    , referToFacilitySigns = EverySet.empty
    }


countCurrentlyPregnantForSelectedMonthTest : Test
countCurrentlyPregnantForSelectedMonthTest =
    let
        endOfJuly =
            Date.fromCalendarDate 2026 Time.Jul 31

        count =
            countCurrentlyPregnantForSelectedMonth endOfJuly False
    in
    describe "countCurrentlyPregnantForSelectedMonth"
        [ test "a pregnancy registered months earlier is still counted" <|
            \_ ->
                -- A woman is counted for every month her pregnancy is open,
                -- not only for the month she was registered in. Reading the
                -- registration date the other way round leaves the card
                -- showing the few women registered on the reference day.
                count [ openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10) ]
                    |> Expect.equal 1
        , test "a pregnancy registered within the month is counted" <|
            \_ ->
                count [ openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Jul 20) ]
                    |> Expect.equal 1
        , test "a pregnancy registered after the month is not counted" <|
            \_ ->
                count [ openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Aug 3) ]
                    |> Expect.equal 0
        , test "an encounter after the month does not place the woman at the facility" <|
            \_ ->
                -- A woman counts for a facility once it has seen her. Reading
                -- her whole encounter list would let a later visit change a
                -- month that has already been reported.
                let
                    pregnancy =
                        openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10)
                in
                count
                    [ { pregnancy | encounters = [ prenatalEncounterOn (Date.fromCalendarDate 2026 Time.Sep 15) ] } ]
                    |> Expect.equal 0
        , test "the CHW count reads the same encounters" <|
            \_ ->
                let
                    pregnancy =
                        openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10)

                    chwEncounter =
                        prenatalEncounterOn (Date.fromCalendarDate 2026 Time.Sep 15)
                in
                countCurrentlyPregnantForSelectedMonth endOfJuly
                    True
                    [ { pregnancy | encounters = [ { chwEncounter | encounterType = ChwFirstEncounter } ] } ]
                    |> Expect.equal 0
        , test "a woman seen only by a CHW is not counted at the health centre" <|
            \_ ->
                let
                    pregnancy =
                        openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10)

                    chwEncounter =
                        prenatalEncounterOn (Date.fromCalendarDate 2026 Time.Apr 1)
                in
                count [ { pregnancy | encounters = [ { chwEncounter | encounterType = ChwFirstEncounter } ] } ]
                    |> Expect.equal 0
        ]


dataItemMergeDuplicatesTest : Test
dataItemMergeDuplicatesTest =
    describe "dataItemMergeDuplicates"
        [ test "a child registered into two participants becomes one item holding both sets of encounters" <|
            \_ ->
                -- The statistics feed builds an item per individual
                -- participant, so keeping one of the two would drop the
                -- encounters recorded against the other.
                dataItemMergeDuplicates
                    [ childSeenAt 1 [ spvEncounter 3 [ NoECDMilstoneWarning ] ]
                    , childSeenAt 1 [ spvEncounter 24 [ WarningECDMilestoneBehind ] ]
                    ]
                    |> List.map (.encounters >> List.length)
                    |> Expect.equal [ 2 ]
        , test "a child-scoreboard item is merged the same way" <|
            \_ ->
                -- The helper is shared with the child-scoreboard feed, whose
                -- items carry a different encounter type.
                dataItemMergeDuplicates
                    [ { identifier = 1, created = day 1, birthDate = day 1, gender = Female, encounters = [ "a" ] }
                    , { identifier = 1, created = day 1, birthDate = day 1, gender = Female, encounters = [ "b" ] }
                    ]
                    |> List.map .encounters
                    |> Expect.equal [ [ "a", "b" ] ]
        , test "distinct children are left alone" <|
            \_ ->
                dataItemMergeDuplicates
                    [ childSeenAt 1 [ spvEncounter 3 [ NoECDMilstoneWarning ] ]
                    , childSeenAt 2 [ spvEncounter 24 [ NoECDMilstoneWarning ] ]
                    ]
                    |> List.map .identifier
                    |> List.sort
                    |> Expect.equal [ 1, 2 ]
        , test "a verdict recorded against the earlier participant still decides the status" <|
            \_ ->
                -- Without the merge the surviving item can be the one that
                -- never carried an ECD verdict, and the child reads as
                -- never assessed.
                dataItemMergeDuplicates
                    [ childSeenAt 1 [ spvEncounter 3 [ NoECDMilstoneWarning ] ]
                    , childSeenAt 1 [ spvEncounter 24 [ NoEncounterWarnings ] ]
                    ]
                    |> List.filterMap (resolveECDStatus (Date.fromCalendarDate 2026 Time.Jul 31))
                    |> Expect.equal [ ECDOnTrack ]
        ]



-- FOLLOW UPS FIXTURES


{-| A day of 2026, the year the follow ups scenarios take place in.
-}
date2026 : Time.Month -> Int -> NominalDate
date2026 =
    Date.fromCalendarDate 2026


lastDayOfAugust : NominalDate
lastDayOfAugust =
    date2026 Time.Aug 31


followUpsVillageId : VillageId
followUpsVillageId =
    toEntityUuid "village"


followUpsPersonId : PersonId
followUpsPersonId =
    toEntityUuid "person"


illnessId : IndividualEncounterParticipantId
illnessId =
    toEntityUuid "illness"


pregnancyId : IndividualEncounterParticipantId
pregnancyId =
    toEntityUuid "pregnancy"


{-| The visit of August 20, at which the August follow ups are written.
-}
augustVisit : EntityUuid a
augustVisit =
    toEntityUuid "august-visit"


{-| The visit that comes after August, on the date given to `followUpsDb`.
-}
septemberVisit : EntityUuid a
septemberVisit =
    toEntityUuid "september-visit"


{-| One resident, with an illness and a pregnancy. Each has a CHW visit on
August 20, and another one on the given date.
-}
followUpsDb : NominalDate -> ModelIndexedDb
followUpsDb dateOfSecondVisit =
    let
        acuteIllnessEncounters =
            Dict.fromList
                [ ( augustVisit, emptyAcuteIllnessEncounter illnessId (date2026 Time.Aug 20) 1 AcuteIllnessEncounterCHW Nothing )
                , ( septemberVisit, emptyAcuteIllnessEncounter illnessId dateOfSecondVisit 2 AcuteIllnessEncounterCHW Nothing )
                ]

        prenatalEncounters =
            Dict.fromList
                [ ( augustVisit, emptyPrenatalEncounter pregnancyId (date2026 Time.Aug 20) ChwFirstEncounter Nothing )
                , ( septemberVisit, emptyPrenatalEncounter pregnancyId dateOfSecondVisit ChwSecondEncounter Nothing )
                ]
    in
    { emptyModelIndexedDb
        | people = Dict.singleton followUpsPersonId (RemoteData.Success testPerson)
        , peopleInVillage =
            Dict.singleton followUpsVillageId
                (RemoteData.Success (Dict.singleton followUpsPersonId testPerson))
        , acuteIllnessEncounters = Dict.map (\_ encounter -> RemoteData.Success encounter) acuteIllnessEncounters
        , acuteIllnessEncountersByParticipant = Dict.singleton illnessId (RemoteData.Success acuteIllnessEncounters)
        , prenatalEncounters = Dict.map (\_ encounter -> RemoteData.Success encounter) prenatalEncounters
        , prenatalEncountersByParticipant = Dict.singleton pregnancyId (RemoteData.Success prenatalEncounters)
    }


followUpMeasurement : String -> NominalDate -> Maybe encounterId -> value -> ( EntityUuid a, Measurement encounterId value )
followUpMeasurement id dateMeasured encounterId value =
    ( toEntityUuid id
    , { dateMeasured = dateMeasured
      , nurse = Nothing
      , healthCenter = Nothing
      , participantId = followUpsPersonId
      , deleted = False
      , encounterId = encounterId
      , value = value
      }
    )


{-| An open nutrition follow up. It can stand for one written at a group
session, at a Nutrition encounter or at a Well Child encounter.
-}
nutritionFollowUp : String -> NominalDate -> FollowUpOption -> ( EntityUuid a, Measurement encounterId NutritionFollowUpValue )
nutritionFollowUp id dateMeasured option =
    followUpMeasurement id
        dateMeasured
        Nothing
        { options = EverySet.singleton option
        , resolutionDate = Nothing
        , assesment = EverySet.empty
        }


acuteIllnessFollowUp : String -> NominalDate -> AcuteIllnessEncounterId -> ( EntityUuid a, Measurement AcuteIllnessEncounterId AcuteIllnessFollowUpValue )
acuteIllnessFollowUp id dateMeasured encounterId =
    followUpMeasurement id
        dateMeasured
        (Just encounterId)
        { options = EverySet.singleton OneWeek
        , resolutionDate = Nothing
        , diagnosis = Just DiagnosisMalariaUncomplicated
        }


prenatalFollowUp : String -> NominalDate -> PrenatalEncounterId -> ( EntityUuid a, Measurement PrenatalEncounterId PrenatalFollowUpValue )
prenatalFollowUp id dateMeasured encounterId =
    followUpMeasurement id
        dateMeasured
        (Just encounterId)
        { options = EverySet.singleton OneWeek
        , resolutionDate = Nothing
        , assesment = AssesmentNormalPregnancy
        }


{-| The given follow up, resolved on the given date, or left open.
-}
withResolution :
    Maybe NominalDate
    -> ( id, Measurement encounterId { value | resolutionDate : Maybe NominalDate } )
    -> ( id, Measurement encounterId { value | resolutionDate : Maybe NominalDate } )
withResolution resolutionDate ( id, followUp ) =
    let
        value =
            followUp.value
    in
    ( id, { followUp | value = { value | resolutionDate = resolutionDate } } )


noFollowUps : FollowUpMeasurements
noFollowUps =
    { nutritionGroup = Dict.empty
    , nutritionIndividual = Dict.empty
    , acuteIllness = Dict.empty
    , prenatal = Dict.empty
    , wellChild = Dict.empty
    , tuberculosis = Dict.empty
    , hiv = Dict.empty
    , traceContacts = Dict.empty
    , prenatalLabs = Dict.empty
    , ncdLabs = Dict.empty
    , nextVisit = Dict.empty
    }


{-| A follow up for each of the Home Visit, Acute Illness and Antenatal Care
cards, all written on the same date, and all with the same resolution. One
written after August belongs to the later visit.
-}
followUpOnEachCard : NominalDate -> Maybe NominalDate -> FollowUpMeasurements
followUpOnEachCard dateMeasured resolutionDate =
    let
        visit =
            if Date.compare dateMeasured lastDayOfAugust == GT then
                septemberVisit

            else
                augustVisit
    in
    { noFollowUps
        | acuteIllness =
            Dict.fromList
                [ acuteIllnessFollowUp "acute-illness" dateMeasured visit
                    |> withResolution resolutionDate
                ]
        , nutritionIndividual =
            Dict.fromList
                [ nutritionFollowUp "nutrition" dateMeasured OneWeek
                    |> withResolution resolutionDate
                ]
        , prenatal =
            Dict.fromList
                [ prenatalFollowUp "prenatal" dateMeasured visit
                    |> withResolution resolutionDate
                ]
    }


{-| The Case Management cards count the follow ups that were open on the
selected date: a past month's last day, or today for the current month.
-}
followUpsTotalsTest : Test
followUpsTotalsTest =
    let
        totals selectedDate followUps =
            getFollowUpsTotals selectedDate
                selectedDate
                (followUpsDb (date2026 Time.Sep 10))
                followUpsVillageId
                followUps

        homeVisits selectedDate nutritionFollowUps =
            let
                ( nutrition, _, _ ) =
                    totals selectedDate { noFollowUps | nutritionIndividual = Dict.fromList nutritionFollowUps }
            in
            nutrition
    in
    describe "getFollowUpsTotals"
        [ test "Home Visit counts a follow up written during the selected past month" <|
            \_ ->
                homeVisits lastDayOfAugust [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneMonth ]
                    |> Expect.equal 1
        , test "Home Visit does not count a follow up written after the selected past month" <|
            \_ ->
                homeVisits lastDayOfAugust [ nutritionFollowUp "september" (date2026 Time.Sep 10) OneDay ]
                    |> Expect.equal 0
        , test "Home Visit counts the child when a later follow up falls due before the past month's own" <|
            \_ ->
                homeVisits lastDayOfAugust
                    [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneMonth
                    , nutritionFollowUp "september" (date2026 Time.Sep 10) OneDay
                    ]
                    |> Expect.equal 1
        , test "Home Visit counts a follow up written today on the first day of the month" <|
            \_ ->
                homeVisits (date2026 Time.Oct 1) [ nutritionFollowUp "today" (date2026 Time.Oct 1) OneDay ]
                    |> Expect.equal 1
        , test "Acute Illness counts an illness followed up in the past month, although a later visit followed it up again" <|
            \_ ->
                totals lastDayOfAugust
                    { noFollowUps
                        | acuteIllness =
                            Dict.fromList
                                [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                , acuteIllnessFollowUp "september" (date2026 Time.Sep 10) septemberVisit
                                ]
                    }
                    |> Expect.equal ( 0, 1, 0 )
        , test "Antenatal Care counts a pregnancy followed up in the past month, although a later visit followed it up again" <|
            \_ ->
                totals lastDayOfAugust
                    { noFollowUps
                        | prenatal =
                            Dict.fromList
                                [ prenatalFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                , prenatalFollowUp "september" (date2026 Time.Sep 10) septemberVisit
                                ]
                    }
                    |> Expect.equal ( 0, 0, 1 )
        ]


{-| August is selected, in the middle of October. The cards show what was
still open when August ended, so a follow up resolved on September 1 counts,
just like one resolved on September 2, or never.
-}
followUpsResolvedAroundMonthEndTest : Test
followUpsResolvedAroundMonthEndTest =
    let
        today =
            date2026 Time.Oct 15

        laterVisit =
            date2026 Time.Sep 10

        augustTotals db =
            getFollowUpsTotals today lastDayOfAugust db followUpsVillageId

        homeVisitsAt selectedDate followUps =
            let
                ( nutrition, _, _ ) =
                    getFollowUpsTotals today selectedDate (followUpsDb laterVisit) followUpsVillageId followUps
            in
            nutrition

        nutritionFollowUps list =
            { noFollowUps | nutritionIndividual = Dict.fromList list }

        firstOfSeptember =
            date2026 Time.Sep 1

        -- The resident had a Home Visit on given date.
        dbWithHomeVisitOn startDate =
            let
                db =
                    followUpsDb laterVisit

                homeVisitsParticipantId =
                    toEntityUuid "home-visits"
            in
            { db
                | individualParticipantsByPerson =
                    Dict.singleton followUpsPersonId
                        (RemoteData.Success <|
                            Dict.singleton homeVisitsParticipantId
                                (emptyIndividualEncounterParticipant startDate followUpsPersonId HomeVisitEncounter (toEntityUuid "health-center"))
                        )
                , homeVisitEncountersByParticipant =
                    Dict.singleton homeVisitsParticipantId
                        (RemoteData.Success <|
                            Dict.singleton (toEntityUuid "home-visit")
                                (emptyHomeVisitEncounter homeVisitsParticipantId startDate Nothing)
                        )
            }

        -- The illness and the pregnancy were both concluded on given date.
        dbWithBothConcludedOn dateConcluded =
            let
                db =
                    followUpsDb laterVisit

                concluded encounterType =
                    let
                        participant =
                            emptyIndividualEncounterParticipant (date2026 Time.Aug 20) followUpsPersonId encounterType (toEntityUuid "health-center")
                    in
                    RemoteData.Success
                        { participant
                            | endDate = Just dateConcluded
                            , dateConcluded = Just dateConcluded
                        }
            in
            { db
                | individualParticipants =
                    Dict.fromList
                        [ ( illnessId, concluded AcuteIllnessEncounter )
                        , ( pregnancyId, concluded AntenatalEncounter )
                        ]
            }
    in
    describe "getFollowUpsTotals, with August selected"
        [ describe "A follow-up written in August and resolved on 1 September counts"
            [ test "A nutrition follow-up written in August and resolved on 1 September counts in Home Visit" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 0, 0 )
            , test "A nutrition follow-up from a group session, resolved on 1 September, counts in Home Visit" <|
                \_ ->
                    { noFollowUps
                        | nutritionGroup =
                            Dict.fromList
                                [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                                    |> withResolution (Just firstOfSeptember)
                                ]
                    }
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 0, 0 )
            , test "A nutrition follow-up from a Well Child encounter, resolved on 1 September, counts in Home Visit" <|
                \_ ->
                    { noFollowUps
                        | wellChild =
                            Dict.fromList
                                [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                                    |> withResolution (Just firstOfSeptember)
                                ]
                    }
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 0, 0 )
            , test "The same holds for the Acute Illness card" <|
                \_ ->
                    { noFollowUps
                        | acuteIllness =
                            Dict.fromList
                                [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                    |> withResolution (Just firstOfSeptember)
                                ]
                    }
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 1, 0 )
            , test "The same holds for the Antenatal Care card" <|
                \_ ->
                    { noFollowUps
                        | prenatal =
                            Dict.fromList
                                [ prenatalFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                    |> withResolution (Just firstOfSeptember)
                                ]
                    }
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 1 )
            , test "It counts when the Dashboard is opened on 1 September, the day it was resolved" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just firstOfSeptember)
                        |> getFollowUpsTotals firstOfSeptember lastDayOfAugust (followUpsDb laterVisit) followUpsVillageId
                        |> Expect.equal ( 1, 1, 1 )
            , test "It counts when it was written on 31 August, the last day of the month" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "august" lastDayOfAugust OneDay
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> homeVisitsAt lastDayOfAugust
                        |> Expect.equal 1
            , test "It counts when it was written in an earlier month, as it was still open when August ended" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "july" (date2026 Time.Jul 20) OneMonth
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> homeVisitsAt lastDayOfAugust
                        |> Expect.equal 1
            , test "It counts when the visit of 1 September that resolved it wrote a new follow-up" <|
                \_ ->
                    { noFollowUps
                        | acuteIllness =
                            Dict.fromList
                                [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                    |> withResolution (Just firstOfSeptember)
                                , acuteIllnessFollowUp "september" firstOfSeptember septemberVisit
                                ]
                        , nutritionIndividual =
                            Dict.fromList
                                [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                                    |> withResolution (Just firstOfSeptember)
                                , nutritionFollowUp "september" firstOfSeptember OneDay
                                ]
                        , prenatal =
                            Dict.fromList
                                [ prenatalFollowUp "august" (date2026 Time.Aug 20) augustVisit
                                    |> withResolution (Just firstOfSeptember)
                                , prenatalFollowUp "september" firstOfSeptember septemberVisit
                                ]
                    }
                        |> augustTotals (followUpsDb firstOfSeptember)
                        |> Expect.equal ( 1, 1, 1 )
            , test "It counts when a Home Visit on 1 September resolved it" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> augustTotals (dbWithHomeVisitOn firstOfSeptember)
                        |> Expect.equal ( 1, 0, 0 )
            , test "It counts when the illness or the pregnancy was concluded on 1 September" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just firstOfSeptember)
                        |> augustTotals (dbWithBothConcludedOn firstOfSeptember)
                        |> Expect.equal ( 1, 1, 1 )
            , test "It counts once for the child, beside another follow-up resolved in August" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "resolved-in-august" (date2026 Time.Aug 10) OneDay
                            |> withResolution (Just (date2026 Time.Aug 20))
                        , nutritionFollowUp "resolved-in-september" (date2026 Time.Aug 20) OneWeek
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> homeVisitsAt lastDayOfAugust
                        |> Expect.equal 1
            , test "A follow-up set to not needed does not count, although resolved on 1 September" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "august" (date2026 Time.Aug 20) FollowUpNotNeeded
                            |> withResolution (Just firstOfSeptember)
                        ]
                        |> homeVisitsAt lastDayOfAugust
                        |> Expect.equal 0
            ]
        , describe "The same holds at the end of other months"
            [ test "with December of the previous year selected, resolved on 1 January" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "december" (Date.fromCalendarDate 2025 Time.Dec 20) OneWeek
                            |> withResolution (Just (date2026 Time.Jan 1))
                        ]
                        |> homeVisitsAt (Date.fromCalendarDate 2025 Time.Dec 31)
                        |> Expect.equal 1
            , test "with February selected, resolved on 1 March" <|
                \_ ->
                    nutritionFollowUps
                        [ nutritionFollowUp "february" (date2026 Time.Feb 20) OneWeek
                            |> withResolution (Just (date2026 Time.Mar 1))
                        ]
                        |> homeVisitsAt (date2026 Time.Feb 28)
                        |> Expect.equal 1
            ]
        , describe "A follow-up resolved on 31 August or earlier does not count"
            [ test "A follow-up resolved on 31 August does not count" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just lastDayOfAugust)
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A follow-up resolved on 30 August does not count" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just (date2026 Time.Aug 30))
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A follow-up resolved on the day it was written does not count" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just (date2026 Time.Aug 20))
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A nutrition follow-up from a group session or a Well Child encounter, resolved on 31 August, does not count" <|
                \_ ->
                    { noFollowUps
                        | nutritionGroup =
                            Dict.fromList
                                [ nutritionFollowUp "group" (date2026 Time.Aug 20) OneWeek
                                    |> withResolution (Just lastDayOfAugust)
                                ]
                        , wellChild =
                            Dict.fromList
                                [ nutritionFollowUp "well-child" (date2026 Time.Aug 20) OneWeek
                                    |> withResolution (Just lastDayOfAugust)
                                ]
                    }
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 0 )
            ]
        , describe "A follow-up resolved on 2 September or later, or still open, counts"
            [ test "A follow-up resolved on 2 September counts" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just (date2026 Time.Sep 2))
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 1, 1 )
            , test "A follow-up resolved later than 2 September counts" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) (Just (date2026 Time.Oct 14))
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 1, 1 )
            , test "A follow-up still open counts" <|
                \_ ->
                    followUpOnEachCard (date2026 Time.Aug 20) Nothing
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 1, 1, 1 )
            ]
        , describe "A follow-up written on or after 1 September does not count"
            [ test "A follow-up written on 1 September does not count while still open" <|
                \_ ->
                    followUpOnEachCard firstOfSeptember Nothing
                        |> augustTotals (followUpsDb firstOfSeptember)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A follow-up written and resolved on 1 September does not count" <|
                \_ ->
                    followUpOnEachCard firstOfSeptember (Just firstOfSeptember)
                        |> augustTotals (followUpsDb firstOfSeptember)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A follow-up written on 1 September and resolved later does not count" <|
                \_ ->
                    followUpOnEachCard firstOfSeptember (Just (date2026 Time.Sep 10))
                        |> augustTotals (followUpsDb firstOfSeptember)
                        |> Expect.equal ( 0, 0, 0 )
            , test "A follow-up written later in September does not count" <|
                \_ ->
                    followUpOnEachCard laterVisit Nothing
                        |> augustTotals (followUpsDb laterVisit)
                        |> Expect.equal ( 0, 0, 0 )
            ]
        , test "no follow-ups count as 0 on every card" <|
            \_ ->
                augustTotals (followUpsDb laterVisit) noFollowUps
                    |> Expect.equal ( 0, 0, 0 )
        ]


{-| The Covid, Malaria and GI "in care" figures of the Acute Illness dashboard
pages, with August selected in the middle of October. They follow the same
dates as the Case Management cards.
-}
acuteIllnessInCareTest : Test
acuteIllnessInCareTest =
    let
        secondVisit =
            date2026 Time.Sep 10

        firstOfSeptember =
            date2026 Time.Sep 1

        withDiagnosis diagnosis ( id, followUp ) =
            let
                value =
                    followUp.value
            in
            ( id, { followUp | value = { value | diagnosis = diagnosis } } )

        inCareWithDb db followUps =
            getAcuteIllnessFollowUpsBreakdownByDiagnosis (date2026 Time.Oct 15)
                lastDayOfAugust
                db
                followUpsVillageId
                { noFollowUps | acuteIllness = Dict.fromList followUps }

        -- What the pages show for an illness of given diagnosis, followed up
        -- at the visit of August 20.
        inCare diagnosis resolutionDate =
            inCareWithDb (followUpsDb secondVisit)
                [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                    |> withDiagnosis (Just diagnosis)
                    |> withResolution resolutionDate
                ]

        -- Every diagnosis the three figures are made of.
        diagnoses =
            [ ( "Covid", DiagnosisCovid19Suspect, ( 1, 0, 0 ) )
            , ( "complicated Malaria", DiagnosisMalariaComplicated, ( 0, 1, 0 ) )
            , ( "uncomplicated Malaria", DiagnosisMalariaUncomplicated, ( 0, 1, 0 ) )
            , ( "uncomplicated Malaria of a pregnant woman", DiagnosisMalariaUncomplicatedAndPregnant, ( 0, 1, 0 ) )
            , ( "complicated GI", DiagnosisGastrointestinalInfectionComplicated, ( 0, 0, 1 ) )
            , ( "uncomplicated GI", DiagnosisGastrointestinalInfectionUncomplicated, ( 0, 0, 1 ) )
            ]

        forEachDiagnosis label resolutionDate expected =
            List.map
                (\( name, diagnosis, figures ) ->
                    test (name ++ ": " ++ label) <|
                        \_ ->
                            inCare diagnosis resolutionDate
                                |> Expect.equal (expected figures)
                )
                diagnoses
    in
    describe "getAcuteIllnessFollowUpsBreakdownByDiagnosis, with August selected"
        [ describe "A follow-up written in August and resolved on 1 September counts in the Covid, Malaria and GI \"in care\" figures" <|
            forEachDiagnosis "a follow-up resolved on 1 September counts" (Just firstOfSeptember) identity
        , describe "A follow-up resolved on 31 August does not count in the \"in care\" figures" <|
            forEachDiagnosis "a follow-up resolved on 31 August does not count" (Just lastDayOfAugust) (always ( 0, 0, 0 ))
        , describe "A follow-up resolved on 2 September counts in the \"in care\" figures" <|
            forEachDiagnosis "a follow-up resolved on 2 September counts" (Just (date2026 Time.Sep 2)) identity
        , describe "A follow-up still open counts in the \"in care\" figures" <|
            forEachDiagnosis "a follow-up still open counts" Nothing identity
        , test "a follow-up without a diagnosis, resolved on 1 September, counts by the diagnosis made at the visit" <|
            \_ ->
                let
                    db =
                        followUpsDb secondVisit

                    diagnosedAtAugustVisit =
                        Dict.map
                            (\_ ->
                                RemoteData.map
                                    (Dict.map
                                        (\id encounter ->
                                            if id == augustVisit then
                                                { encounter | diagnosis = DiagnosisCovid19Suspect }

                                            else
                                                encounter
                                        )
                                    )
                            )
                            db.acuteIllnessEncountersByParticipant
                in
                inCareWithDb { db | acuteIllnessEncountersByParticipant = diagnosedAtAugustVisit }
                    [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                        |> withDiagnosis Nothing
                        |> withResolution (Just firstOfSeptember)
                    ]
                    |> Expect.equal ( 1, 0, 0 )
        , test "an illness of another diagnosis, resolved on 1 September, is in none of the figures" <|
            \_ ->
                inCare DiagnosisFeverOfUnknownOrigin (Just firstOfSeptember)
                    |> Expect.equal ( 0, 0, 0 )
        , test "a follow-up resolved on 1 September counts when the visit that resolved it wrote a new one" <|
            \_ ->
                inCareWithDb (followUpsDb firstOfSeptember)
                    [ acuteIllnessFollowUp "august" (date2026 Time.Aug 20) augustVisit
                        |> withResolution (Just firstOfSeptember)
                    , acuteIllnessFollowUp "september" firstOfSeptember septemberVisit
                    ]
                    |> Expect.equal ( 0, 1, 0 )
        , test "a follow-up written on 1 September does not count, open or resolved later" <|
            \_ ->
                [ Nothing, Just firstOfSeptember, Just (date2026 Time.Sep 10) ]
                    |> List.map
                        (\resolutionDate ->
                            inCareWithDb (followUpsDb firstOfSeptember)
                                [ acuteIllnessFollowUp "september" firstOfSeptember septemberVisit
                                    |> withResolution resolutionDate
                                ]
                        )
                    |> Expect.equal (List.repeat 3 ( 0, 0, 0 ))
        ]


{-| With the current month selected, the selected date is today. A follow up
resolved today is done with, so neither the cards nor the "in care" figures
count it.
-}
followUpsOfCurrentMonthTest : Test
followUpsOfCurrentMonthTest =
    let
        shownOn today resolutionDate =
            let
                figures func =
                    func today today (followUpsDb (date2026 Time.Sep 10)) followUpsVillageId (followUpOnEachCard (date2026 Time.Aug 20) resolutionDate)
            in
            { cards = figures getFollowUpsTotals
            , inCare = figures getAcuteIllnessFollowUpsBreakdownByDiagnosis
            }

        nothingShown =
            { cards = ( 0, 0, 0 ), inCare = ( 0, 0, 0 ) }

        allShown =
            { cards = ( 1, 1, 1 ), inCare = ( 0, 1, 0 ) }
    in
    describe "With the current month selected"
        [ test "a follow-up resolved today does not count" <|
            \_ ->
                shownOn (date2026 Time.Aug 25) (Just (date2026 Time.Aug 25))
                    |> Expect.equal nothingShown
        , test "a follow-up resolved today does not count on the last day of the month" <|
            \_ ->
                shownOn lastDayOfAugust (Just lastDayOfAugust)
                    |> Expect.equal nothingShown
        , test "a follow-up of last month resolved today does not count on the first day of the month" <|
            \_ ->
                shownOn (date2026 Time.Sep 1) (Just (date2026 Time.Sep 1))
                    |> Expect.equal nothingShown
        , test "a follow-up written and resolved today does not count" <|
            \_ ->
                shownOn (date2026 Time.Aug 20) (Just (date2026 Time.Aug 20))
                    |> Expect.equal nothingShown
        , test "a follow-up resolved yesterday does not count" <|
            \_ ->
                shownOn (date2026 Time.Aug 25) (Just (date2026 Time.Aug 24))
                    |> Expect.equal nothingShown
        , test "a follow-up still open counts" <|
            \_ ->
                shownOn (date2026 Time.Aug 25) Nothing
                    |> Expect.equal allShown
        ]


{-| A Home Visit done in August answers the follow up, even when the server got
it in September, and so marked the follow up as resolved then. The visit has to
be loaded for that to show.
-}
fetchForSelectedMonthTest : Test
fetchForSelectedMonthTest =
    let
        healthCenterId =
            toEntityUuid "health-center"

        followUps =
            { noFollowUps
                | nutritionIndividual =
                    Dict.fromList
                        [ nutritionFollowUp "august" (date2026 Time.Aug 20) OneWeek
                            |> withResolution (Just (date2026 Time.Sep 1))
                        ]
            }

        followUpsFor monthGap =
            let
                db =
                    followUpsDb (date2026 Time.Sep 10)

                model =
                    emptyModel (Just followUpsVillageId)
            in
            fetch (date2026 Time.Oct 15)
                healthCenterId
                { db | followUpMeasurements = Dict.singleton healthCenterId (RemoteData.Success followUps) }
                { model | monthGap = monthGap }
    in
    describe "Dashboard fetch"
        [ test "loads the visits of a child whose follow up was open at the end of the selected month" <|
            \_ ->
                followUpsFor 2
                    |> List.member (FetchIndividualEncounterParticipantsForPeople [ followUpsPersonId ])
                    |> Expect.equal True
        , test "does not load them when the follow up was resolved by the end of the selected month" <|
            \_ ->
                followUpsFor 1
                    |> List.member (FetchIndividualEncounterParticipantsForPeople [ followUpsPersonId ])
                    |> Expect.equal False
        ]


resolveDayAfterSelectedDateTest : Test
resolveDayAfterSelectedDateTest =
    describe "resolveDayAfterSelectedDate"
        [ test "a past month's last day gives the first day of the next month" <|
            \_ ->
                resolveDayAfterSelectedDate (Date.fromCalendarDate 2026 Time.Aug 31)
                    |> Expect.equal (Date.fromCalendarDate 2026 Time.Sep 1)
        , test "the first day of the current month gives the day after it" <|
            \_ ->
                resolveDayAfterSelectedDate (Date.fromCalendarDate 2026 Time.Oct 1)
                    |> Expect.equal (Date.fromCalendarDate 2026 Time.Oct 2)
        ]


countCurrentlyPregnantWithDangerSignsForSelectedMonthTest : Test
countCurrentlyPregnantWithDangerSignsForSelectedMonthTest =
    let
        firstOfOctober =
            Date.fromCalendarDate 2026 Time.Oct 1

        pregnancy =
            openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10)

        encounterWith dangerSign startDate =
            let
                encounter =
                    prenatalEncounterOn startDate
            in
            { encounter | dangerSigns = EverySet.singleton dangerSign }
    in
    describe "countCurrentlyPregnantWithDangerSignsForSelectedMonth"
        [ test "an encounter today without danger signs clears last month's, on the first day of the month" <|
            \_ ->
                countCurrentlyPregnantWithDangerSignsForSelectedMonth firstOfOctober
                    False
                    [ { pregnancy
                        | encounters =
                            [ encounterWith VaginalBleeding (Date.fromCalendarDate 2026 Time.Sep 15)
                            , encounterWith NoDangerSign firstOfOctober
                            ]
                      }
                    ]
                    |> Expect.equal 0
        ]


previousThreeMonthsNewestFirstTest : Test
previousThreeMonthsNewestFirstTest =
    let
        -- Every month key the statistics can hold.
        resultFor currentMonth =
            List.range 1 13
                |> List.map (\month -> ( month, () ))
                |> Dict.fromList
                |> previousThreeMonthsNewestFirst currentMonth
                |> List.map Tuple.first
    in
    describe "previousThreeMonthsNewestFirst"
        [ test "January lists December, November, October" <|
            \_ ->
                resultFor 1
                    |> Expect.equal [ 12, 11, 10 ]
        , test "February lists January before the previous year's months" <|
            \_ ->
                resultFor 2
                    |> Expect.equal [ 1, 12, 11 ]
        , test "March lists February, January, December" <|
            \_ ->
                resultFor 3
                    |> Expect.equal [ 2, 1, 12 ]
        , test "July lists June, May, April" <|
            \_ ->
                resultFor 7
                    |> Expect.equal [ 6, 5, 4 ]
        , test "December lists November, October, September" <|
            \_ ->
                resultFor 12
                    |> Expect.equal [ 11, 10, 9 ]
        , test "a month with no entry is left out" <|
            \_ ->
                Dict.fromList [ ( 1, () ), ( 11, () ) ]
                    |> previousThreeMonthsNewestFirst 2
                    |> List.map Tuple.first
                    |> Expect.equal [ 1, 11 ]
        ]


{-| A prenatal visit of `encounterType` on `startDate`, whose Next Steps
referral recorded `referrals`.
-}
visitWithReferrals : PrenatalEncounterType -> NominalDate -> List ReferToFacilitySign -> PrenatalEncounterDataItem
visitWithReferrals encounterType startDate referrals =
    let
        encounter =
            prenatalEncounterOn startDate
    in
    { encounter
        | encounterType = encounterType
        , referToFacilitySigns = EverySet.fromList referrals
    }


{-| A nurse antenatal visit on `startDate` where the woman was referred to the
hospital.
-}
nurseHospitalReferralOn : NominalDate -> PrenatalEncounterDataItem
nurseHospitalReferralOn startDate =
    visitWithReferrals NurseEncounter startDate [ ReferToHospital, ReferralFormHospital ]


{-| An open pregnancy of person `identifier`, holding `encounters`.
-}
pregnancyWithVisits : PersonIdentifier -> List PrenatalEncounterDataItem -> PrenatalDataItem
pregnancyWithVisits identifier encounters =
    let
        pregnancy =
            openPregnancyRegisteredOn (Date.fromCalendarDate 2026 Time.Mar 10)
    in
    { pregnancy | identifier = identifier, encounters = encounters }


{-| A CHW visit of `encounterType` on `startDate` where the woman was sent to
the health centre, with the referral form handed and an escort.
-}
chwHealthCentreReferralOn : PrenatalEncounterType -> NominalDate -> PrenatalEncounterDataItem
chwHealthCentreReferralOn encounterType startDate =
    let
        encounter =
            prenatalEncounterOn startDate
    in
    { encounter
        | encounterType = encounterType
        , sendToHCSigns = EverySet.fromList [ HandReferrerForm, PrenatalAccompanyToHC, ReferToHealthCenter ]
    }


countHospitalReferralsForSelectedMonthTest : Test
countHospitalReferralsForSelectedMonthTest =
    let
        endOfJuly =
            day 31

        count =
            countHospitalReferralsForSelectedMonth endOfJuly

        -- One pregnancy whose only visit is a nurse visit on `startDate`
        -- recording `referrals`.
        nurseVisitOnly startDate referrals =
            [ pregnancyWithVisits 1 [ visitWithReferrals NurseEncounter startDate referrals ] ]
    in
    describe "countHospitalReferralsForSelectedMonth"
        [ describe "A pregnancy referred to the hospital at a nurse visit (antenatal or postpartum) in the selected month counts in Hospital Referrals for that month"
            [ test "a pregnancy referred to the hospital at a nurse antenatal visit in the selected month counts" <|
                \_ ->
                    -- The nurse records the hospital referral in Next Steps;
                    -- nothing is recorded among the health-centre signs.
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (day 12) ] ]
                        |> Expect.equal 1
            , test "a pregnancy referred to the hospital at a nurse postpartum visit in the selected month counts" <|
                \_ ->
                    -- The pregnancy concluded with a live birth earlier in the
                    -- month; the postpartum visit after it still counts.
                    let
                        pregnancy =
                            pregnancyWithVisits 1
                                [ prenatalEncounterOn (Date.fromCalendarDate 2026 Time.Jun 2)
                                , visitWithReferrals NursePostpartumEncounter (day 20) [ ReferToHospital ]
                                ]
                    in
                    count
                        [ { pregnancy
                            | dateConcluded = Just (day 5)
                            , outcome = Just (Pregnancy OutcomeLiveAtTerm)
                            , deliveryLocation = Just FacilityDelivery
                          }
                        ]
                        |> Expect.equal 1
            , test "the hospital referral counts without the referral form being handed" <|
                \_ ->
                    -- Whether the form was handed is a separate answer; the
                    -- referral itself is what is counted.
                    count (nurseVisitOnly (day 12) [ ReferToHospital ])
                        |> Expect.equal 1
            , test "a hospital referral recorded beside a referral to another service counts" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [ ReferToHospital, ReferToMentalHealthSpecialist, ReferralFormMentalHealthSpecialist ])
                        |> Expect.equal 1
            , test "a referral on the first day of the selected month counts" <|
                \_ ->
                    count (nurseVisitOnly (day 1) [ ReferToHospital ])
                        |> Expect.equal 1
            , test "a referral on the last day of the selected month counts" <|
                \_ ->
                    count (nurseVisitOnly (day 31) [ ReferToHospital ])
                        |> Expect.equal 1
            , test "a referral at a later nurse visit counts, after an earlier visit without one" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1
                            [ visitWithReferrals NurseEncounter (Date.fromCalendarDate 2026 Time.May 4) [ NoReferToFacilitySigns ]
                            , nurseHospitalReferralOn (day 12)
                            ]
                        ]
                        |> Expect.equal 1
            , test "a referral at the first nurse visit counts, before a later visit without one in the same month" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1
                            [ nurseHospitalReferralOn (day 3)
                            , visitWithReferrals NurseEncounter (day 24) [ NoReferToFacilitySigns ]
                            ]
                        ]
                        |> Expect.equal 1
            , test "two pregnancies each referred in the selected month count as two" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (day 8) ]
                        , pregnancyWithVisits 2 [ visitWithReferrals NursePostpartumEncounter (day 15) [ ReferToHospital ] ]
                        ]
                        |> Expect.equal 2
            , test "only the referred pregnancy counts, beside one that was not referred" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (day 8) ]
                        , pregnancyWithVisits 2 [ visitWithReferrals NurseEncounter (day 9) [ NoReferToFacilitySigns ] ]
                        ]
                        |> Expect.equal 1
            , test "no pregnancies count as 0" <|
                \_ ->
                    count []
                        |> Expect.equal 0
            ]
        , describe "A pregnancy referred to the hospital at two nurse visits in the same month counts once, the same way the card counts today"
            [ test "a pregnancy referred to the hospital at two nurse visits in the same month counts once" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (day 6), nurseHospitalReferralOn (day 27) ] ]
                        |> Expect.equal 1
            , test "a pregnancy referred at an antenatal and a postpartum nurse visit in the same month counts once" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1
                            [ nurseHospitalReferralOn (day 2)
                            , visitWithReferrals NursePostpartumEncounter (day 29) [ ReferToHospital ]
                            ]
                        ]
                        |> Expect.equal 1
            ]
        , describe "A nurse visit where the nurse answered that the woman was not referred to the hospital doesn't count"
            [ test "a nurse visit where the nurse answered that the woman was not referred to the hospital doesn't count" <|
                \_ ->
                    -- Answering "no" with a reason stores the 'none' value.
                    count (nurseVisitOnly (day 12) [ NoReferToFacilitySigns ])
                        |> Expect.equal 0
            , test "a nurse visit with no referral answer stored doesn't count" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [])
                        |> Expect.equal 0
            ]
        , describe "Referrals to other services (mental health specialist, ARV programme, NCD programme, ultrasound) don't count"
            [ test "a referral to a mental health specialist doesn't count" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [ ReferToMentalHealthSpecialist, ReferralFormMentalHealthSpecialist, AccompanyToMentalHealthSpecialist ])
                        |> Expect.equal 0
            , test "a referral to the ARV programme doesn't count" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [ ReferToARVProgram, ReferralFormARVProgram, AccompanyToARVProgram ])
                        |> Expect.equal 0
            , test "a referral to the NCD programme doesn't count" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [ ReferToNCDProgram, ReferralFormNCDProgram, AccompanyToNCDProgram ])
                        |> Expect.equal 0
            , test "a referral to ultrasound doesn't count" <|
                \_ ->
                    count (nurseVisitOnly (day 12) [ ReferToUltrasound, ReferralFormUltrasound ])
                        |> Expect.equal 0
            , test "referrals to every other service at once don't count" <|
                \_ ->
                    count
                        (nurseVisitOnly (day 12)
                            [ ReferToARVProgram
                            , ReferToMentalHealthSpecialist
                            , ReferToNCDProgram
                            , ReferToUltrasound
                            ]
                        )
                        |> Expect.equal 0
            , test "a referral to the health centre recorded at a nurse visit doesn't count" <|
                \_ ->
                    -- The card counts hospital referrals; a health-centre
                    -- sign on a nurse visit, with no hospital referral, is
                    -- not one.
                    let
                        encounter =
                            prenatalEncounterOn (day 12)
                    in
                    count [ pregnancyWithVisits 1 [ { encounter | sendToHCSigns = EverySet.singleton ReferToHealthCenter } ] ]
                        |> Expect.equal 0
            ]
        , describe "A CHW visit's referral to the health centre doesn't count"
            [ test "a CHW visit's referral to the health centre doesn't count" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ chwHealthCentreReferralOn ChwFirstEncounter (day 12) ] ]
                        |> Expect.equal 0
            , test "a referral to the health centre at any kind of CHW visit doesn't count" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1 [ chwHealthCentreReferralOn ChwFirstEncounter (day 3) ]
                        , pregnancyWithVisits 2 [ chwHealthCentreReferralOn ChwSecondEncounter (day 10) ]
                        , pregnancyWithVisits 3 [ chwHealthCentreReferralOn ChwThirdPlusEncounter (day 17) ]
                        , pregnancyWithVisits 4 [ chwHealthCentreReferralOn ChwPostpartumEncounter (day 24) ]
                        ]
                        |> Expect.equal 0
            , test "a pregnancy sent to the health centre by a CHW and referred to the hospital by the nurse counts once" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1
                            [ chwHealthCentreReferralOn ChwSecondEncounter (day 4)
                            , nurseHospitalReferralOn (day 5)
                            ]
                        ]
                        |> Expect.equal 1
            ]
        , describe "A hospital referral at a nurse visit in another month doesn't count in the selected month"
            [ test "a hospital referral at a nurse visit in another month doesn't count in the selected month" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (Date.fromCalendarDate 2026 Time.Jun 12) ] ]
                        |> Expect.equal 0
            , test "a referral on the last day of the previous month doesn't count" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (Date.fromCalendarDate 2026 Time.Jun 30) ] ]
                        |> Expect.equal 0
            , test "a referral on the first day of the next month doesn't count" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (Date.fromCalendarDate 2026 Time.Aug 1) ] ]
                        |> Expect.equal 0
            , test "a referral in the same month of the previous year doesn't count" <|
                \_ ->
                    count [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (Date.fromCalendarDate 2025 Time.Jul 12) ] ]
                        |> Expect.equal 0
            , test "a pregnancy referred last month and seen this month without a referral doesn't count" <|
                \_ ->
                    count
                        [ pregnancyWithVisits 1
                            [ nurseHospitalReferralOn (Date.fromCalendarDate 2026 Time.Jun 20)
                            , visitWithReferrals NurseEncounter (day 18) [ NoReferToFacilitySigns ]
                            ]
                        ]
                        |> Expect.equal 0
            , test "a pregnancy referred in the selected month and the next is counted in each" <|
                \_ ->
                    let
                        pregnancies =
                            [ pregnancyWithVisits 1
                                [ nurseHospitalReferralOn (day 20)
                                , nurseHospitalReferralOn (Date.fromCalendarDate 2026 Time.Aug 14)
                                ]
                            ]
                    in
                    [ count pregnancies
                    , countHospitalReferralsForSelectedMonth (Date.fromCalendarDate 2026 Time.Aug 31) pregnancies
                    ]
                        |> Expect.equal [ 1, 1 ]
            ]
        ]


{-| One pregnancy as the dashboard data carries it, with a nurse visit in
July 2026. `referrals` is the visit's `referrals` field, or `Nothing` for data
generated before that field existed.
-}
prenatalDataItemJson : Maybe Json.Encode.Value -> Json.Encode.Value
prenatalDataItemJson referrals =
    Json.Encode.object
        [ ( "id", Json.Encode.int 1 )
        , ( "created", Json.Encode.string "2026-03-10" )
        , ( "expected_date_concluded", Json.Encode.string "2026-12-01" )
        , ( "date_concluded", Json.Encode.null )
        , ( "outcome", Json.Encode.null )
        , ( "delivery_location", Json.Encode.null )
        , ( "encounters"
          , Json.Encode.list Json.Encode.object
                [ [ ( "start_date", Json.Encode.string "2026-07-12" )
                  , ( "encounter_type", Json.Encode.string "nurse" )
                  , ( "danger_signs", Json.Encode.list Json.Encode.string [ "none" ] )
                  , ( "diagnoses", Json.Encode.list Json.Encode.string [] )
                  , ( "send_to_hc", Json.Encode.list Json.Encode.string [] )
                  ]
                    ++ (Maybe.map (\value -> [ ( "referrals", value ) ]) referrals
                            |> Maybe.withDefault []
                       )
                ]
          )
        ]


hospitalReferralsInSavedDataTest : Test
hospitalReferralsInSavedDataTest =
    let
        -- Decodes one pregnancy and reads the card for July 2026.
        countDecoded json =
            Json.Decode.decodeValue decodePrenatalDataItem json
                |> Result.map (List.singleton >> countHospitalReferralsForSelectedMonth (day 31))

        strings =
            Json.Encode.list Json.Encode.string
    in
    describe "A device whose saved dashboard data has no hospital referrals still shows the dashboard, with 0 on this card, until new data arrives"
        [ test "a device whose saved dashboard data has no hospital referrals still shows the dashboard, with 0 on this card" <|
            \_ ->
                -- Data saved before the field existed has no `referrals` on
                -- its visits. It must still decode, or the dashboard is gone.
                countDecoded (prenatalDataItemJson Nothing)
                    |> Expect.equal (Ok 0)
        , test "saved dashboard data without referrals still decodes as a whole" <|
            \_ ->
                -- The whole stored record, as it is read on start, with a
                -- pregnancy whose visit has no `referrals` field.
                statsWithGenerationDate
                    |> encodeDashboardStatsRaw
                    |> List.map
                        (\( key, value ) ->
                            if key == "prenatal_data" then
                                ( key, Json.Encode.list identity [ prenatalDataItemJson Nothing ] )

                            else
                                ( key, value )
                        )
                    |> Json.Encode.object
                    |> Json.Decode.decodeValue decodeDashboardStatsRaw
                    |> Result.map (.prenatalData >> countHospitalReferralsForSelectedMonth (day 31))
                    |> Expect.equal (Ok 0)
        , test "a null referrals value decodes, with 0 on this card" <|
            \_ ->
                countDecoded (prenatalDataItemJson (Just Json.Encode.null))
                    |> Expect.equal (Ok 0)
        , test "an empty referrals list decodes, with 0 on this card" <|
            \_ ->
                countDecoded (prenatalDataItemJson (Just (strings [])))
                    |> Expect.equal (Ok 0)
        , test "new data with a hospital referral at a nurse visit shows on this card" <|
            \_ ->
                countDecoded (prenatalDataItemJson (Just (strings [ "hospital", "hospital-referral-form" ])))
                    |> Expect.equal (Ok 1)
        , test "a referral value this version does not know is dropped, and the hospital referral beside it still counts" <|
            \_ ->
                countDecoded (prenatalDataItemJson (Just (strings [ "a-future-facility", "hospital" ])))
                    |> Expect.equal (Ok 1)
        , test "new data with a hospital referral is still counted after it is saved and read back" <|
            \_ ->
                -- Downloaded data is re-encoded before it is stored, and
                -- decoded again on the next start.
                { statsWithGenerationDate | prenatalData = [ pregnancyWithVisits 1 [ nurseHospitalReferralOn (day 12) ] ] }
                    |> encodeDashboardStatsRaw
                    |> Json.Encode.object
                    |> Json.Decode.decodeValue decodeDashboardStatsRaw
                    |> Result.map (.prenatalData >> countHospitalReferralsForSelectedMonth (day 31))
                    |> Expect.equal (Ok 1)
        ]


{-| Statistics holding only the given children, and no missed sessions.
-}
statsWithBeneficiaries : List ChildrenBeneficiariesStats -> DashboardStats
statsWithBeneficiaries childrenBeneficiaries =
    { caseManagement = { thisYear = [], lastYear = [] }
    , childrenBeneficiaries = childrenBeneficiaries
    , completedPrograms = []
    , familyPlanning = []
    , missedSessions = []
    , totalEncounters = { global = Dict.empty, villages = Dict.empty }
    , timestamp = ""
    , statsGeneratedDate = Nothing
    }


{-| A boy who is in the program from `memberSince`, and graduates long after
any month these tests look at.
-}
beneficiary : PersonIdentifier -> NominalDate -> NominalDate -> ChildrenBeneficiariesStats
beneficiary identifier birthDate memberSince =
    { identifier = identifier
    , gender = Male
    , birthDate = birthDate
    , memberSince = memberSince
    , motherIdentifier = Nothing
    , graduationDate = Date.fromCalendarDate 2028 Time.Dec 31
    }


missedSessionOn : NominalDate -> ChildrenBeneficiariesStats -> ParticipantStats
missedSessionOn expectedDate child =
    { identifier = child.identifier
    , gender = child.gender
    , birthDate = child.birthDate
    , motherIdentifier = child.motherIdentifier
    , expectedDate = expectedDate
    }


malnourishedChild : ChildrenBeneficiariesStats -> MalnorishedNutritionData
malnourishedChild child =
    { identifier = child.identifier
    , birthDate = child.birthDate
    , gender = child.gender
    , nutritionStatus = Moderate
    }


type alias BeneficiariesTableFigures =
    { total : List Int
    , new : List Int
    , missed : List Int
    , malnourished : List Int
    }


{-| The table as the page shows it on `today`. Every child is also
malnourished, and missed a session on the day they joined, so that a child who
joined within the selected period is in all four rows.
-}
tableFigures : NominalDate -> FilterPeriod -> FilterGender -> List ChildrenBeneficiariesStats -> BeneficiariesTableFigures
tableFigures today period gender children =
    let
        initialModel =
            emptyModel Nothing

        model =
            { initialModel | period = period, beneficiariesGender = gender }

        statsWithChildren =
            statsWithBeneficiaries children

        stats =
            { statsWithChildren
                | missedSessions = List.map (\child -> missedSessionOn child.memberSince child) children
            }
    in
    generateBeneficiariesTableFigures today
        model
        stats
        (filterStatsWithinPeriod today period stats)
        (List.map malnourishedChild children)


{-| The table with the same counts in all four rows.
-}
allRows : List Int -> BeneficiariesTableFigures
allRows counts =
    { total = counts
    , new = counts
    , missed = counts
    , malnourished = counts
    }


generateBeneficiariesTableFiguresTest : Test
generateBeneficiariesTableFiguresTest =
    let
        -- Last month is July, which ends on the 31st.
        today =
            Date.fromCalendarDate 2026 Time.Aug 15

        joinedInJuly birthDate =
            beneficiary 1 birthDate (day 10)

        boysLastMonth children =
            tableFigures today LastMonth Boys children

        -- 5 months old on July 31st, and 6 months old since August 10th.
        turnedSixMonthsInAugust =
            joinedInJuly (Date.fromCalendarDate 2026 Time.Feb 10)

        boysThisMonth birthDate =
            tableFigures today ThisMonth Boys [ beneficiary 1 birthDate (Date.fromCalendarDate 2026 Time.Aug 5) ]
    in
    describe "generateBeneficiariesTableFigures"
        [ describe "With Last month selected, each child is placed by their age on the last day of last month"
            [ test "a child in each column, all of whom have since grown into the next one" <|
                \_ ->
                    -- On July 31st they are 5, 8 and 11 months old. By August
                    -- 15th they have turned 6, 9 and 12 months. The fourth is
                    -- 20 months old, and in the last column either way.
                    [ Date.fromCalendarDate 2026 Time.Feb 10
                    , Date.fromCalendarDate 2025 Time.Nov 10
                    , Date.fromCalendarDate 2025 Time.Aug 10
                    , Date.fromCalendarDate 2024 Time.Nov 10
                    ]
                        |> List.indexedMap (\index birthDate -> beneficiary index birthDate (day 10))
                        |> boysLastMonth
                        |> Expect.equal (allRows [ 1, 1, 1, 1 ])
            , test "a child who turned 9 months on the last day of last month is under 9-11" <|
                \_ ->
                    boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2025 Time.Oct 31) ]
                        |> Expect.equal (allRows [ 0, 0, 1, 0 ])
            , test "a child who turned 9 months the day after is under 6-8" <|
                \_ ->
                    boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2025 Time.Nov 1) ]
                        |> Expect.equal (allRows [ 0, 1, 0, 0 ])
            , test "a child who turned 12 months on the last day of last month is under 12-25" <|
                \_ ->
                    boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2025 Time.Jul 31) ]
                        |> Expect.equal (allRows [ 0, 0, 0, 1 ])
            , test "a child who turned 12 months the day after is under 9-11" <|
                \_ ->
                    boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2025 Time.Aug 1) ]
                        |> Expect.equal (allRows [ 0, 0, 1, 0 ])
            , test "in January, last month is December of the year before" <|
                \_ ->
                    -- 5 months old on December 31st, 6 months old on January 10th.
                    tableFigures (Date.fromCalendarDate 2026 Time.Jan 20)
                        LastMonth
                        Boys
                        [ beneficiary 1 (Date.fromCalendarDate 2025 Time.Jul 10) (Date.fromCalendarDate 2025 Time.Dec 5) ]
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            , test "on March 31st, last month ends on February 28th" <|
                \_ ->
                    -- 5 months old on February 28th, 6 months old on March 10th.
                    tableFigures (Date.fromCalendarDate 2026 Time.Mar 31)
                        LastMonth
                        Boys
                        [ beneficiary 1 (Date.fromCalendarDate 2025 Time.Sep 10) (Date.fromCalendarDate 2026 Time.Feb 5) ]
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            , test "a child born on the 31st turns 6 months on the last day of a shorter last month" <|
                \_ ->
                    -- Last month is February, which ends on the 28th.
                    tableFigures (Date.fromCalendarDate 2026 Time.Mar 15)
                        LastMonth
                        Boys
                        [ beneficiary 1 (Date.fromCalendarDate 2025 Time.Aug 31) (Date.fromCalendarDate 2026 Time.Feb 5) ]
                        |> Expect.equal (allRows [ 0, 1, 0, 0 ])
            , test "the same holds at 9 months, while 12 months are reached on the birthday" <|
                \_ ->
                    [ Date.fromCalendarDate 2025 Time.May 31, Date.fromCalendarDate 2025 Time.Mar 1, Date.fromCalendarDate 2025 Time.Feb 28 ]
                        |> List.indexedMap (\index birthDate -> beneficiary index birthDate (Date.fromCalendarDate 2026 Time.Feb 5))
                        |> tableFigures (Date.fromCalendarDate 2026 Time.Mar 15) LastMonth Boys
                        |> Expect.equal (allRows [ 0, 0, 2, 1 ])
            , test "girls are placed the same way, and boys are left out of their figures" <|
                \_ ->
                    let
                        girl =
                            { turnedSixMonthsInAugust | identifier = 2, gender = Female }
                    in
                    tableFigures today LastMonth Girls [ turnedSixMonthsInAugust, girl ]
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            , test "no children give zeros in every column" <|
                \_ ->
                    boysLastMonth []
                        |> Expect.equal (allRows [ 0, 0, 0, 0 ])
            ]
        , describe "A child who was 5 months old that day and has since turned 6 months is under 0-5"
            [ test "a child who was 5 months old that day and has since turned 6 months is under 0-5" <|
                \_ ->
                    boysLastMonth [ turnedSixMonthsInAugust ]
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            , test "a child who turned 6 months the day after the last day of last month is under 0-5" <|
                \_ ->
                    boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2026 Time.Feb 1) ]
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            ]
        , test "A child who turned 6 months on that day is under 6-8" <|
            \_ ->
                boysLastMonth [ joinedInJuly (Date.fromCalendarDate 2026 Time.Jan 31) ]
                    |> Expect.equal (allRows [ 0, 1, 0, 0 ])
        , describe "This applies to all four rows: total, new, missed session and malnourished"
            [ test "total" <|
                \_ ->
                    -- Joined long before last month, so is not new.
                    boysLastMonth [ { turnedSixMonthsInAugust | memberSince = Date.fromCalendarDate 2026 Time.Mar 1 } ]
                        |> (\figures -> ( figures.total, figures.new ))
                        |> Expect.equal ( [ 1, 0, 0, 0 ], [ 0, 0, 0, 0 ] )
            , test "new" <|
                \_ ->
                    boysLastMonth [ turnedSixMonthsInAugust ]
                        |> .new
                        |> Expect.equal [ 1, 0, 0, 0 ]
            , test "missed session" <|
                \_ ->
                    boysLastMonth [ turnedSixMonthsInAugust ]
                        |> .missed
                        |> Expect.equal [ 1, 0, 0, 0 ]
            , test "malnourished" <|
                \_ ->
                    boysLastMonth [ turnedSixMonthsInAugust ]
                        |> .malnourished
                        |> Expect.equal [ 1, 0, 0, 0 ]
            ]
        , test "The figures stay in the same columns on any day of the current month" <|
            \_ ->
                -- The first turned 6 months on July 31st. The others turn 6
                -- months on August 1st, 10th and 28th. Lists the days of August
                -- on which the table differs from what July 31st makes of them.
                let
                    children =
                        [ Date.fromCalendarDate 2026 Time.Jan 31
                        , Date.fromCalendarDate 2026 Time.Feb 1
                        , Date.fromCalendarDate 2026 Time.Feb 10
                        , Date.fromCalendarDate 2026 Time.Feb 28
                        ]
                            |> List.indexedMap (\index birthDate -> beneficiary index birthDate (day 10))
                in
                List.range 1 31
                    |> List.filter
                        (\dayOfAugust ->
                            tableFigures (Date.fromCalendarDate 2026 Time.Aug dayOfAugust) LastMonth Boys children
                                /= allRows [ 3, 1, 0, 0 ]
                        )
                    |> Expect.equal []
        , describe "This month uses the age today"
            [ test "a child who turned 6 months earlier this month is under 6-8" <|
                \_ ->
                    boysThisMonth (Date.fromCalendarDate 2026 Time.Feb 10)
                        |> Expect.equal (allRows [ 0, 1, 0, 0 ])
            , test "a child who turns 6 months today is under 6-8" <|
                \_ ->
                    boysThisMonth (Date.fromCalendarDate 2026 Time.Feb 15)
                        |> Expect.equal (allRows [ 0, 1, 0, 0 ])
            , test "a child who turns 6 months tomorrow is under 0-5" <|
                \_ ->
                    -- Still this month, so the age on the last day of this
                    -- month would put them under 6-8.
                    boysThisMonth (Date.fromCalendarDate 2026 Time.Feb 16)
                        |> Expect.equal (allRows [ 1, 0, 0, 0 ])
            ]
        , describe "A child who joined on the last day of last month counts in last month's total"
            [ test "a child who joined on the last day of last month counts in last month's total, as well as being new" <|
                \_ ->
                    -- 4 months old in July and in August, so only the joining
                    -- date matters here.
                    boysLastMonth [ beneficiary 1 (Date.fromCalendarDate 2026 Time.Mar 20) (day 31) ]
                        |> (\figures -> ( figures.total, figures.new ))
                        |> Expect.equal ( [ 1, 0, 0, 0 ], [ 1, 0, 0, 0 ] )
            , test "a child who joined on February 28th counts in February's total, read on March 31st" <|
                \_ ->
                    tableFigures (Date.fromCalendarDate 2026 Time.Mar 31)
                        LastMonth
                        Boys
                        [ beneficiary 1 (Date.fromCalendarDate 2025 Time.Dec 5) (Date.fromCalendarDate 2026 Time.Feb 28) ]
                        |> .total
                        |> Expect.equal [ 1, 0, 0, 0 ]
            , test "a child who joined on the first day of this month is not in last month's total" <|
                \_ ->
                    boysLastMonth [ beneficiary 1 (Date.fromCalendarDate 2026 Time.Mar 20) (Date.fromCalendarDate 2026 Time.Aug 1) ]
                        |> .total
                        |> Expect.equal [ 0, 0, 0, 0 ]
            ]
        ]


generateTotalBeneficiariesMonthlyDuringPastYearTest : Test
generateTotalBeneficiariesMonthlyDuringPastYearTest =
    let
        today =
            Date.fromCalendarDate 2026 Time.Aug 15

        joinedOn memberSince =
            beneficiary 1 (Date.fromCalendarDate 2025 Time.Aug 1) memberSince

        totalsOf months totals =
            List.map (\month -> Dict.get month totals) months
    in
    describe "generateTotalBeneficiariesMonthlyDuringPastYear"
        [ describe "In the monthly charts, a child who joined on the last day of a month counts in that month's total"
            [ test "a child who joined on June 30th counts from June on, and not in May" <|
                \_ ->
                    [ joinedOn (Date.fromCalendarDate 2026 Time.Jun 30) ]
                        |> statsWithBeneficiaries
                        |> generateTotalBeneficiariesMonthlyDuringPastYear today
                        |> totalsOf [ 5, 6, 7, 8 ]
                        |> Expect.equal [ Just 0, Just 1, Just 1, Just 1 ]
            , test "it holds for every past month of the charts" <|
                \_ ->
                    -- The charts run from September 2025 to August 2026. For
                    -- each finished month, a child who joined on its last day. Lists
                    -- the months whose total leaves that child out.
                    [ ( 9, Date.fromCalendarDate 2025 Time.Sep 30 )
                    , ( 10, Date.fromCalendarDate 2025 Time.Oct 31 )
                    , ( 11, Date.fromCalendarDate 2025 Time.Nov 30 )
                    , ( 12, Date.fromCalendarDate 2025 Time.Dec 31 )
                    , ( 1, Date.fromCalendarDate 2026 Time.Jan 31 )
                    , ( 2, Date.fromCalendarDate 2026 Time.Feb 28 )
                    , ( 3, Date.fromCalendarDate 2026 Time.Mar 31 )
                    , ( 4, Date.fromCalendarDate 2026 Time.Apr 30 )
                    , ( 5, Date.fromCalendarDate 2026 Time.May 31 )
                    , ( 6, Date.fromCalendarDate 2026 Time.Jun 30 )
                    , ( 7, Date.fromCalendarDate 2026 Time.Jul 31 )
                    ]
                        |> List.filter
                            (\( month, lastDayOfMonth ) ->
                                ([ joinedOn lastDayOfMonth ]
                                    |> statsWithBeneficiaries
                                    |> generateTotalBeneficiariesMonthlyDuringPastYear today
                                    |> Dict.get month
                                )
                                    /= Just 1
                            )
                        |> List.map Tuple.first
                        |> Expect.equal []
            , test "a child who joined today, the last day of the current month, counts in its total" <|
                \_ ->
                    [ joinedOn (Date.fromCalendarDate 2026 Time.Aug 31) ]
                        |> statsWithBeneficiaries
                        |> generateTotalBeneficiariesMonthlyDuringPastYear (Date.fromCalendarDate 2026 Time.Aug 31)
                        |> totalsOf [ 7, 8 ]
                        |> Expect.equal [ Just 0, Just 1 ]
            , test "statistics generated on the last day of a month, and read the month after, count a child who joined that day" <|
                \_ ->
                    let
                        stats =
                            statsWithBeneficiaries [ joinedOn (day 31) ]
                    in
                    { stats | statsGeneratedDate = Just (day 31) }
                        |> generateTotalBeneficiariesMonthlyDuringPastYear (Date.fromCalendarDate 2026 Time.Aug 3)
                        |> totalsOf [ 6, 7 ]
                        |> Expect.equal [ Just 0, Just 1 ]
            , test "a child listed twice, who joined on the last day of a month, counts once" <|
                \_ ->
                    [ joinedOn (day 31), joinedOn (day 31) ]
                        |> statsWithBeneficiaries
                        |> generateTotalBeneficiariesMonthlyDuringPastYear today
                        |> Dict.get 7
                        |> Expect.equal (Just 1)
            , test "a child who joined on the first day of a month is not in the total of the month before" <|
                \_ ->
                    [ joinedOn (day 1) ]
                        |> statsWithBeneficiaries
                        |> generateTotalBeneficiariesMonthlyDuringPastYear today
                        |> totalsOf [ 6, 7 ]
                        |> Expect.equal [ Just 0, Just 1 ]
            ]
        ]



-- MONTHLY CHARTS FIXTURES


{-| The day the monthly charts are read on, which is also the day the statistics
were generated. The charts run from September 2025 to August 2026.
-}
chartsDate : NominalDate
chartsDate =
    date2026 Time.Aug 15


{-| A child who is in the program during all the months of the charts.
-}
enrolledChild : PersonIdentifier -> ChildrenBeneficiariesStats
enrolledChild identifier =
    beneficiary identifier (date2026 Time.Jan 1) (Date.fromCalendarDate 2025 Time.Jan 1)


{-| A child who was in the program until July 20th, so is enrolled in July and
not in August.
-}
graduatedInJuly : PersonIdentifier -> ChildrenBeneficiariesStats
graduatedInJuly identifier =
    let
        child =
            enrolledChild identifier
    in
    { child | graduationDate = day 20 }


{-| The 13 months the server sends for each measure, with no measurement in any
month but the given ones.
-}
measuredIn : List ( Int, NutritionStatus ) -> Dict Int NutritionValue
measuredIn classes =
    List.range 1 13
        |> List.map
            (\month ->
                ( month
                , Dict.fromList classes
                    |> Dict.get month
                    |> Maybe.map (\class -> { class = class, value = "1.0" })
                    |> Maybe.withDefault { class = Neutral, value = "X" }
                )
            )
        |> Dict.fromList


{-| A child without a measurement in any month.
-}
notMeasured : CaseNutrition
notMeasured =
    { stunting = measuredIn []
    , underweight = measuredIn []
    , wasting = measuredIn []
    , muac = measuredIn []
    , nutritionSigns = measuredIn []
    }


childWithNutrition : PersonIdentifier -> CaseNutrition -> CaseManagement
childWithNutrition identifier nutrition =
    { identifier = identifier
    , birthDate = date2026 Time.Jan 1
    , gender = Female
    , nutrition = nutrition
    }


{-| A child weighed in the given months, and measured in no other way.
-}
weighedChild : PersonIdentifier -> List ( Int, NutritionStatus ) -> CaseManagement
weighedChild identifier classes =
    childWithNutrition identifier { notMeasured | underweight = measuredIn classes }


chartsStats : List ( ProgramType, List ChildrenBeneficiariesStats ) -> List ( ProgramType, List CaseManagement ) -> DashboardStatsRaw
chartsStats enrolled measured =
    { statsWithGenerationDate
        | childrenBeneficiaries = Dict.fromList enrolled
        , caseManagement = { thisYear = Dict.fromList measured, lastYear = Dict.empty }
        , statsGeneratedDate = Just chartsDate
    }


{-| Statistics of children who are all in the FBF program.
-}
fbfStats : List ChildrenBeneficiariesStats -> List CaseManagement -> DashboardStatsRaw
fbfStats enrolled measured =
    chartsStats [ ( ProgramFbf, enrolled ) ] [ ( ProgramFbf, measured ) ]


{-| What the Total Beneficiaries and the Incidence charts show for a month.
-}
type alias MonthInCharts =
    { total : Maybe TotalBeneficiaries
    , incidence : Maybe TotalBeneficiaries
    }


monthInFilteredCharts : FilterProgramType -> Maybe VillageId -> Int -> DashboardStatsRaw -> MonthInCharts
monthInFilteredCharts programFilter villageFilter month stats =
    let
        data =
            generateAssembledData chartsDate stats programFilter villageFilter
                |> .nutritionPageData
    in
    { total = Dict.get month data.totalsGraphData
    , incidence = Dict.get month data.newCasesGraphData
    }


monthInCharts : Int -> DashboardStatsRaw -> MonthInCharts
monthInCharts =
    monthInFilteredCharts FilterAllPrograms Nothing


underweightFigure : { severe : Int, moderate : Int } -> TotalBeneficiaries
underweightFigure { severe, moderate } =
    { emptyTotalBeneficiaries | underweight = { severeNutrition = severe, moderateNutrition = moderate } }


inBothCharts : TotalBeneficiaries -> MonthInCharts
inBothCharts figure =
    { total = Just figure, incidence = Just figure }


severeUnderweightInBothCharts : Int -> MonthInCharts
severeUnderweightInBothCharts percentage =
    inBothCharts (underweightFigure { severe = percentage, moderate = 0 })


nothingInBothCharts : MonthInCharts
nothingInBothCharts =
    inBothCharts emptyTotalBeneficiaries


{-| The months in which the charts show anything but what is expected. An
invalid percentage is not equal to 0, so its month is listed as well.
-}
monthsOtherThan : (Int -> MonthInCharts) -> (Int -> MonthInCharts) -> List Int
monthsOtherThan expected actual =
    List.range 1 12
        |> List.filter (\month -> actual month /= expected month)


{-| 10 children are enrolled, and one of them is severely underweight. Child
100, who graduated in July, is weighed in August and is severely underweight.
-}
tenEnrolledAndOneGraduate : DashboardStatsRaw
tenEnrolledAndOneGraduate =
    fbfStats
        (graduatedInJuly 100 :: List.map enrolledChild (List.range 1 10))
        [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 8, Severe ) ] ]


monthlyChartsTest : Test
monthlyChartsTest =
    let
        village =
            toEntityUuid "charts-village"
    in
    describe "generateAssembledData, the monthly charts"
        [ describe "In both charts, a month's total is every child enrolled that month, plus every child measured that month"
            [ test "a child who is measured and healthy, and is not enrolled, is in the total" <|
                \_ ->
                    fbfStats [ enrolledChild 1 ]
                        [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 8, Good ) ] ]
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 50)
            , test "a child who is moderately underweight, and is not enrolled, is in the total" <|
                \_ ->
                    fbfStats [ enrolledChild 1 ]
                        [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 8, Moderate ) ] ]
                        |> monthInCharts 8
                        |> Expect.equal (inBothCharts (underweightFigure { severe = 50, moderate = 50 }))
            , test "a child measured the month before they joined is in that month's total" <|
                \_ ->
                    -- Child 100 is weighed in July, and joined in August. July
                    -- has 3 enrolled children and one measured child. In August
                    -- all 4 are enrolled, and none is malnourished.
                    let
                        stats =
                            fbfStats
                                (beneficiary 100 (date2026 Time.Jan 1) (date2026 Time.Aug 5)
                                    :: List.map enrolledChild [ 1, 2, 3 ]
                                )
                                [ weighedChild 100 [ ( 7, Severe ) ] ]
                    in
                    ( monthInCharts 7 stats, monthInCharts 8 stats )
                        |> Expect.equal ( severeUnderweightInBothCharts 25, nothingInBothCharts )
            , test "a child who is still severely underweight is not a new case, and is in the Incidence total" <|
                \_ ->
                    -- Child 100 was already severely underweight in July. Child
                    -- 1 is the only new case of August: 1 of 11.
                    fbfStats
                        (graduatedInJuly 100 :: List.map enrolledChild (List.range 1 10))
                        [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 7, Severe ), ( 8, Severe ) ] ]
                        |> monthInCharts 8
                        |> Expect.equal
                            { total = Just (underweightFigure { severe = 18, moderate = 0 })
                            , incidence = Just (underweightFigure { severe = 9, moderate = 0 })
                            }
            , test "the total is the same for stunting, underweight, wasting and MUAC" <|
                \_ ->
                    -- Child 100 is not enrolled, and has a different result in
                    -- each measure. Child 1 is enrolled and was not measured.
                    fbfStats [ enrolledChild 1 ]
                        [ childWithNutrition 100
                            { notMeasured
                                | stunting = measuredIn [ ( 8, Severe ) ]
                                , underweight = measuredIn [ ( 8, Moderate ) ]
                                , wasting = measuredIn [ ( 8, Good ) ]
                                , muac = measuredIn [ ( 8, Severe ) ]
                            }
                        ]
                        |> monthInCharts 8
                        |> Expect.equal
                            (inBothCharts
                                { stunting = { severeNutrition = 50, moderateNutrition = 0 }
                                , underweight = { severeNutrition = 0, moderateNutrition = 50 }
                                , wasting = { severeNutrition = 0, moderateNutrition = 0 }
                                , muac = { severeNutrition = 50, moderateNutrition = 0 }
                                }
                            )
            , describe "a child with a single measurement, of any kind, counts as measured"
                ([ ( "stunting", { notMeasured | stunting = measuredIn [ ( 8, Good ) ] } )
                 , ( "underweight", { notMeasured | underweight = measuredIn [ ( 8, Good ) ] } )
                 , ( "wasting", { notMeasured | wasting = measuredIn [ ( 8, Good ) ] } )
                 , ( "MUAC", { notMeasured | muac = measuredIn [ ( 8, Good ) ] } )
                 , ( "nutrition signs", { notMeasured | nutritionSigns = measuredIn [ ( 8, Good ) ] } )
                 ]
                    |> List.map
                        (\( label, nutrition ) ->
                            test label <|
                                \_ ->
                                    fbfStats [ enrolledChild 1 ]
                                        [ weighedChild 1 [ ( 8, Severe ) ], childWithNutrition 100 nutrition ]
                                        |> monthInCharts 8
                                        |> Expect.equal (severeUnderweightInBothCharts 50)
                        )
                )
            , test "a child who is not enrolled counts only in the month of the measurement, whichever month it is" <|
                \_ ->
                    -- Nobody is enrolled. For each month of the charts, a child
                    -- weighed in that month only. Lists the months for which the
                    -- charts differ from 100% in that month and 0% in the rest.
                    List.range 1 12
                        |> List.filter
                            (\measuredMonth ->
                                let
                                    stats =
                                        fbfStats [] [ weighedChild 100 [ ( measuredMonth, Severe ) ] ]

                                    expected month =
                                        if month == measuredMonth then
                                            severeUnderweightInBothCharts 100

                                        else
                                            nothingInBothCharts
                                in
                                not (List.isEmpty (monthsOtherThan expected (\month -> monthInCharts month stats)))
                            )
                        |> Expect.equal []
            , test "a child who is not enrolled, and has no measurement that month, is not in the total" <|
                \_ ->
                    -- Child 100 was weighed in July only. Child 101 has no
                    -- measurement in any month, and child 102 no months at all.
                    fbfStats [ enrolledChild 1 ]
                        [ weighedChild 1 [ ( 8, Severe ) ]
                        , weighedChild 100 [ ( 7, Good ) ]
                        , childWithNutrition 101 notMeasured
                        , childWithNutrition 102 emptyCaseNutrition
                        ]
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 100)
            , test "a child measured only in the month before the charts begin is in none of their totals" <|
                \_ ->
                    -- Child 1 is severely underweight in all months, so is not
                    -- a new case in any of them.
                    let
                        stats =
                            fbfStats [ enrolledChild 1 ]
                                [ weighedChild 1 (List.map (\month -> ( month, Severe )) (List.range 1 13))
                                , weighedChild 100 [ ( 13, Severe ) ]
                                ]
                    in
                    monthsOtherThan
                        (\_ ->
                            { total = Just (underweightFigure { severe = 100, moderate = 0 })
                            , incidence = Just emptyTotalBeneficiaries
                            }
                        )
                        (\month -> monthInCharts month stats)
                        |> Expect.equal []
            , test "a child measured in the same month of last year is not in this year's total" <|
                \_ ->
                    let
                        stats =
                            fbfStats [ enrolledChild 1 ] [ weighedChild 1 [ ( 8, Severe ) ] ]
                    in
                    { stats
                        | caseManagement =
                            { thisYear = stats.caseManagement.thisYear
                            , lastYear = Dict.singleton ProgramFbf [ weighedChild 100 [ ( 8, Severe ) ] ]
                            }
                    }
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 100)
            ]
        , describe "A child who is both counts once"
            [ test "a child who is enrolled and measured counts once" <|
                \_ ->
                    fbfStats [ enrolledChild 1, enrolledChild 2 ]
                        [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 2 [ ( 8, Good ) ] ]
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 50)
            , test "a child who is enrolled in one program, and measured in another, counts once" <|
                \_ ->
                    chartsStats [ ( ProgramFbf, [ enrolledChild 1, enrolledChild 2 ] ) ]
                        [ ( ProgramIndividual, [ weighedChild 1 [ ( 8, Severe ) ] ] ) ]
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 50)
            , test "a child who is not enrolled, and is measured in two programs, counts once" <|
                \_ ->
                    chartsStats [ ( ProgramFbf, [ enrolledChild 1 ] ) ]
                        [ ( ProgramChw, [ weighedChild 100 [ ( 8, Severe ) ] ] )
                        , ( ProgramIndividual, [ weighedChild 100 [ ( 8, Good ) ] ] )
                        ]
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 50)
            ]
        , describe "10 children are enrolled, one of them severely underweight, and so is a child who graduated last month: the chart shows 2 of 11, so 18%"
            [ test "in both charts" <|
                \_ ->
                    tenEnrolledAndOneGraduate
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 18)
            , test "when the statistics of August are read in September" <|
                \_ ->
                    { tenEnrolledAndOneGraduate | statsGeneratedDate = Just lastDayOfAugust }
                        |> (\stats -> generateAssembledData (date2026 Time.Sep 3) stats FilterAllPrograms Nothing)
                        |> .nutritionPageData
                        |> (\data -> { total = Dict.get 8 data.totalsGraphData, incidence = Dict.get 8 data.newCasesGraphData })
                        |> Expect.equal (severeUnderweightInBothCharts 18)
            , test "when the statistics do not carry the date they were generated on" <|
                \_ ->
                    { tenEnrolledAndOneGraduate | statsGeneratedDate = Nothing }
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 18)
            ]
        , describe "A month with nobody enrolled and nobody measured shows 0%"
            [ test "in every month, when there are no children at all" <|
                \_ ->
                    monthsOtherThan (always nothingInBothCharts)
                        (\month -> monthInCharts month (fbfStats [] []))
                        |> Expect.equal []
            , test "in the months before the first child joined" <|
                \_ ->
                    -- Child 1 joined in August, and is severely underweight.
                    let
                        stats =
                            fbfStats [ beneficiary 1 (date2026 Time.Jan 1) (date2026 Time.Aug 5) ]
                                [ weighedChild 1 [ ( 8, Severe ) ] ]

                        expected month =
                            if month == 8 then
                                severeUnderweightInBothCharts 100

                            else
                                nothingInBothCharts
                    in
                    monthsOtherThan expected (\month -> monthInCharts month stats)
                        |> Expect.equal []
            , test "when the only children listed have no measurement and are not enrolled" <|
                \_ ->
                    fbfStats [ graduatedInJuly 100 ] [ childWithNutrition 100 notMeasured ]
                        |> monthInCharts 8
                        |> Expect.equal nothingInBothCharts
            , test "a month with children enrolled and nobody measured shows 0% as well" <|
                \_ ->
                    fbfStats [ enrolledChild 1 ] []
                        |> monthInCharts 8
                        |> Expect.equal nothingInBothCharts
            ]
        , test "Nobody is enrolled, two children are measured and one of them is severely underweight: the chart shows 50%" <|
            \_ ->
                fbfStats [] [ weighedChild 100 [ ( 8, Severe ) ], weighedChild 101 [ ( 8, Good ) ] ]
                    |> monthInCharts 8
                    |> Expect.equal (severeUnderweightInBothCharts 50)
        , describe "A percentage never goes above 100"
            [ test "when more children are malnourished than enrolled" <|
                \_ ->
                    fbfStats [ enrolledChild 1 ]
                        (List.map (\identifier -> weighedChild identifier [ ( 8, Severe ) ]) [ 1, 100, 101, 102 ])
                        |> monthInCharts 8
                        |> Expect.equal (severeUnderweightInBothCharts 100)
            , test "in any month, chart or measure" <|
                \_ ->
                    -- One child is enrolled. Three others are measured in every
                    -- month, and go back and forth between severe and moderate,
                    -- so they are new cases time and again. Lists the percentages
                    -- that are not between 0 and 100.
                    let
                        backAndForth =
                            List.range 1 13
                                |> List.map
                                    (\month ->
                                        if modBy 2 month == 0 then
                                            ( month, Severe )

                                        else
                                            ( month, Moderate )
                                    )
                                |> measuredIn

                        malnourishedInAll =
                            { stunting = backAndForth
                            , underweight = backAndForth
                            , wasting = backAndForth
                            , muac = backAndForth
                            , nutritionSigns = backAndForth
                            }

                        data =
                            fbfStats [ enrolledChild 1 ]
                                (List.map (\identifier -> childWithNutrition identifier malnourishedInAll) [ 100, 101, 102 ])
                                |> (\stats -> generateAssembledData chartsDate stats FilterAllPrograms Nothing)
                                |> .nutritionPageData
                    in
                    (Dict.values data.totalsGraphData ++ Dict.values data.newCasesGraphData)
                        |> List.concatMap (\figure -> [ figure.stunting, figure.underweight, figure.wasting, figure.muac ])
                        |> List.concatMap (\nutrition -> [ nutrition.severeNutrition, nutrition.moderateNutrition ])
                        |> List.filter (\percentage -> not (percentage >= 0 && percentage <= 100))
                        |> Expect.equal []
            ]
        , describe "The same holds under every program and village filter"
            [ describe "a program filter counts the children enrolled or measured in that program, and no others"
                ([ ( "ACHI", FilterProgramAchi, ProgramAchi )
                 , ( "FBF", FilterProgramFbf, ProgramFbf )
                 , ( "PMTCT", FilterProgramPmtct, ProgramPmtct )
                 , ( "Sorwathe", FilterProgramSorwathe, ProgramSorwathe )
                 ]
                    |> List.map
                        (\( label, programFilter, selectedProgram ) ->
                            test label <|
                                \_ ->
                                    -- The selected program has 3 enrolled children,
                                    -- one of them severely underweight, and a
                                    -- graduate who is too: 2 of 4. Every other
                                    -- program has an enrolled and a graduated
                                    -- child of its own, both severely underweight.
                                    let
                                        otherPrograms =
                                            [ ProgramAchi, ProgramChw, ProgramFbf, ProgramIndividual, ProgramPmtct, ProgramSorwathe ]
                                                |> List.filter ((/=) selectedProgram)
                                                |> List.indexedMap (\index program -> ( program, 200 + 10 * index ))
                                    in
                                    chartsStats
                                        (( selectedProgram, graduatedInJuly 100 :: List.map enrolledChild [ 1, 2, 3 ] )
                                            :: List.map (Tuple.mapSecond (\identifier -> [ enrolledChild identifier ])) otherPrograms
                                        )
                                        (( selectedProgram, [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 8, Severe ) ] ] )
                                            :: List.map
                                                (Tuple.mapSecond
                                                    (\identifier ->
                                                        [ weighedChild identifier [ ( 8, Severe ) ]
                                                        , weighedChild (identifier + 1) [ ( 8, Severe ) ]
                                                        ]
                                                    )
                                                )
                                                otherPrograms
                                        )
                                        |> monthInFilteredCharts programFilter Nothing 8
                                        |> Expect.equal (severeUnderweightInBothCharts 50)
                        )
                )
            , test "a child measured in the selected program, and enrolled only in another, is in the total" <|
                \_ ->
                    chartsStats
                        [ ( ProgramAchi, [ enrolledChild 1 ] ), ( ProgramFbf, [ enrolledChild 2 ] ) ]
                        [ ( ProgramAchi, [ weighedChild 2 [ ( 8, Severe ) ] ] ) ]
                        |> monthInFilteredCharts FilterProgramAchi Nothing 8
                        |> Expect.equal (severeUnderweightInBothCharts 50)
            , test "a program with no children shows 0%, while another has some" <|
                \_ ->
                    tenEnrolledAndOneGraduate
                        |> monthInFilteredCharts FilterProgramAchi Nothing 8
                        |> Expect.equal nothingInBothCharts
            , test "all programs count the children of every program, each of them once" <|
                \_ ->
                    -- Children 1, 2 and 3 are enrolled, the first in two
                    -- programs. Children 100 and 101 are only measured, one at
                    -- an individual visit and one by a CHW. One of 5 is severely
                    -- underweight.
                    chartsStats
                        [ ( ProgramAchi, [ enrolledChild 1, enrolledChild 2 ] )
                        , ( ProgramFbf, [ enrolledChild 1, enrolledChild 3 ] )
                        ]
                        [ ( ProgramChw, [ weighedChild 101 [ ( 8, Good ) ] ] )
                        , ( ProgramIndividual, [ weighedChild 100 [ ( 8, Severe ) ] ] )
                        ]
                        |> monthInFilteredCharts FilterAllPrograms Nothing 8
                        |> Expect.equal (severeUnderweightInBothCharts 20)
            , test "a village counts its own residents who are enrolled or measured, and no others" <|
                \_ ->
                    -- Residents 1 and 2 are enrolled. Resident 100 is measured
                    -- by a CHW. Child 3 is enrolled and child 101 is measured,
                    -- and both live elsewhere. One of 3 is severely underweight.
                    let
                        stats =
                            chartsStats
                                [ ( ProgramFbf, List.map enrolledChild [ 1, 2, 3 ] ) ]
                                [ ( ProgramChw, [ weighedChild 100 [ ( 8, Severe ) ], weighedChild 101 [ ( 8, Severe ) ] ] ) ]
                    in
                    { stats
                        | villagesWithResidents =
                            Dict.fromList
                                [ ( village, [ 1, 2, 100 ] )
                                , ( toEntityUuid "another-village", [ 3, 101 ] )
                                ]
                    }
                        |> monthInFilteredCharts FilterProgramCommunity (Just village) 8
                        |> Expect.equal (severeUnderweightInBothCharts 33)
            , test "a village without children shows 0%" <|
                \_ ->
                    { tenEnrolledAndOneGraduate | villagesWithResidents = Dict.singleton village [] }
                        |> monthInFilteredCharts FilterProgramCommunity (Just village) 8
                        |> Expect.equal nothingInBothCharts
            , test "the community filter shows 0% as long as no village is selected" <|
                \_ ->
                    tenEnrolledAndOneGraduate
                        |> monthInFilteredCharts FilterProgramCommunity Nothing 8
                        |> Expect.equal nothingInBothCharts
            ]
        , test "The Beneficiaries table on the statistics page does not change" <|
            \_ ->
                -- The table is built from the same statistics as the charts. It
                -- counts enrolled children only, so a child who is measured and
                -- not enrolled is in the charts' total and not in the table.
                -- The enrolled child is 7 months old.
                let
                    stats =
                        fbfStats [ enrolledChild 1 ] [ weighedChild 1 [ ( 8, Severe ) ], weighedChild 100 [ ( 8, Severe ) ] ]
                            |> (\raw -> generateAssembledData chartsDate raw FilterAllPrograms Nothing)
                            |> .stats

                    initialModel =
                        emptyModel Nothing
                in
                generateBeneficiariesTableFigures chartsDate
                    { initialModel | period = ThisMonth, beneficiariesGender = Boys }
                    stats
                    (filterStatsWithinPeriod chartsDate ThisMonth stats)
                    []
                    |> Expect.equal
                        { total = [ 0, 1, 0, 0 ]
                        , new = [ 0, 0, 0, 0 ]
                        , missed = [ 0, 0, 0, 0 ]
                        , malnourished = [ 0, 0, 0, 0 ]
                        }
        ]


all : Test
all =
    describe "Pages.Dashboard.Utils"
        [ caseManagementMergeDuplicatesTest
        , countChildrenSeenForSelectedMonthTest
        , countCurrentlyPregnantForSelectedMonthTest
        , countImmunizationStatusesTest
        , resolveECDStatusTest
        , countCurrentlyPregnantWithDangerSignsForSelectedMonthTest
        , dataItemMergeDuplicatesTest
        , fetchForSelectedMonthTest
        , followUpsTotalsTest
        , followUpsResolvedAroundMonthEndTest
        , acuteIllnessInCareTest
        , followUpsOfCurrentMonthTest
        , generateBeneficiariesTableFiguresTest
        , generateTotalBeneficiariesMonthlyDuringPastYearTest
        , countHospitalReferralsForSelectedMonthTest
        , hospitalReferralsInSavedDataTest
        , monthlyChartsTest
        , previousThreeMonthsNewestFirstTest
        , resolveDayAfterSelectedDateTest
        , statsStorageRoundTripTest
        ]

module Backend.NutritionEncounter.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (IndividualEncounterParticipantId, NutritionEncounterId, PersonId)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..), emptyIndividualEncounterParticipant)
import Backend.Measurement.Model
    exposing
        ( ChildNutritionSign(..)
        , HeadCircumferenceInCm(..)
        , HeightInCm(..)
        , MeasurementNote(..)
        , MuacInCm(..)
        , NutritionAssessment(..)
        , NutritionMeasurements
        , WeightInKg(..)
        )
import Backend.Measurement.Utils exposing (nutritionAssessmentToString)
import Backend.Model exposing (ModelIndexedDb, emptyModelIndexedDb)
import Backend.NutritionEncounter.Model exposing (NutritionEncounterType(..), emptyNutritionEncounter)
import Backend.NutritionEncounter.Utils
    exposing
        ( addEarlierVisits
        , generateNutritionAssessment
        , resolveAllWeightMeasurementsForChild
        , resolveLatestValue
        , resolvePreviousValuesSetForChild
        , zScoreWeightForAgeModerate
        , zScoreWeightForAgeSevere
        )
import Backend.Person.Model exposing (Person)
import Backend.Utils exposing (resolveIndividualParticipantForPerson, resolveIndividualParticipantWithDuplicates)
import Date
import EverySet exposing (EverySet)
import Expect
import Gizra.NominalDate exposing (NominalDate)
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (fromEntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures
    exposing
        ( ChildWeight
        , WeightPlace(..)
        , childWeight
        , dbWithChildWeights
        , dbWithWellChildVisits
        , earlierVisit
        , earlierVisitsRecord
        , emptyWellChildMeasurements
        , linearWeightForAgeZScores
        , testChild
        , wrapMeasurement
        )
import Time
import ZScore.Model



-- FIXTURES


{-| The reference "current date" used across the tests.
-}
currentDate : NominalDate
currentDate =
    Date.fromCalendarDate 2020 Time.Jun 1


{-| The shared child fixture, 3 months old by default; `birthDate` is varied
per test via `childAgedMonths`. `gender` does not affect the paths under test
(the weight-for-age path is kept inert by passing `Nothing` for weight and an
empty `ZScore.Model`).
-}
baseChild : Person
baseChild =
    testChild (Date.add Date.Months -3 currentDate)


{-| A child whose birth date places it `months` months before `currentDate`.
-}
childAgedMonths : Int -> Person
childAgedMonths months =
    { baseChild | birthDate = Just (Date.add Date.Months -months currentDate) }



-- PART 1 — PURE UNDERWEIGHT CLASSIFIERS
--
-- Oracle = WHO weight-for-age z-score:
--   severe   z <= -3
--   moderate -3 < z <= -2


zScoreWeightForAgeSevereTest : Test
zScoreWeightForAgeSevereTest =
    describe "zScoreWeightForAgeSevere (WHO: severe = z <= -3)"
        [ test "-3.5 -> True" <|
            \_ ->
                zScoreWeightForAgeSevere -3.5
                    |> Expect.equal True
        , test "-3.0 -> True (boundary)" <|
            \_ ->
                zScoreWeightForAgeSevere -3.0
                    |> Expect.equal True
        , test "-2.5 -> False" <|
            \_ ->
                zScoreWeightForAgeSevere -2.5
                    |> Expect.equal False
        ]


zScoreWeightForAgeModerateUnderSixMonthsTest : Test
zScoreWeightForAgeModerateUnderSixMonthsTest =
    let
        -- Under 6 months: classification uses the current z-score only; the
        -- previous z-score is ignored.
        child =
            childAgedMonths 3

        classify zScore previousZScore =
            zScoreWeightForAgeModerate currentDate child zScore previousZScore
    in
    describe "zScoreWeightForAgeModerate, child under 6mo (WHO: moderate = -3 < z <= -2)"
        [ test "-2.5 -> True" <|
            \_ ->
                classify -2.5 Nothing
                    |> Expect.equal True
        , test "-2.0 -> True (boundary)" <|
            \_ ->
                classify -2.0 Nothing
                    |> Expect.equal True
        , test "-1.5 -> False (above moderate band)" <|
            \_ ->
                classify -1.5 Nothing
                    |> Expect.equal False
        , test "-3.0 -> False (that is severe, not moderate)" <|
            \_ ->
                classify -3.0 Nothing
                    |> Expect.equal False
        ]


zScoreWeightForAgeModerateSixMonthsPlusTest : Test
zScoreWeightForAgeModerateSixMonthsPlusTest =
    let
        -- 6+ months: classification requires BOTH the current and the previous
        -- encounter's z-score to be in the moderate band.
        child =
            childAgedMonths 12

        classify zScore previousZScore =
            zScoreWeightForAgeModerate currentDate child zScore previousZScore
    in
    describe "zScoreWeightForAgeModerate, child 6+ months (requires two consecutive moderate readings)"
        [ test "current -2.5 + previous Just -2.5 -> True" <|
            \_ ->
                classify -2.5 (Just -2.5)
                    |> Expect.equal True
        , test "current -2.5 + previous Just -1.5 -> False (previous not moderate)" <|
            \_ ->
                classify -2.5 (Just -1.5)
                    |> Expect.equal False
        , test "[FINDING] current -2.5 + previous Nothing -> False (no previous encounter)" <|
            \_ ->
                -- For a child 6+ months, a single moderate reading with no
                -- previous encounter is NOT classified as moderate: the code
                -- requires two consecutive moderate encounters, which goes
                -- beyond the tab's plain "z between -2 and -3" definition.
                classify -2.5 Nothing
                    |> Expect.equal False
        ]



-- PART 2 — generateNutritionAssessment (orchestrator)
--
-- Scoped to the MUAC and nutrition-signs paths, which do NOT need WHO z-score
-- data: we pass `ZScore.Model.emptyModel` for `zscores` and `Nothing` for the
-- weight arg, so the weight-for-age path is inert.
--
-- Oracle (Nutrition tab MUAC): normal > 12.5, moderate 11.5-12.5, severe <= 11.5.


childId : PersonId
childId =
    toEntityUuid "child-1"


{-| A `ModelIndexedDb` with `child` inserted into `db.people` as a successful
WebData value (read via `Dict.get childId db.people |> Maybe.andThen
RemoteData.toMaybe`). `db.people` is an `AssocList.Dict`.
-}
dbWithChild : Person -> ModelIndexedDb
dbWithChild child =
    { emptyModelIndexedDb
        | people = Dict.insert childId (Success child) emptyModelIndexedDb.people
    }


{-| Run `generateNutritionAssessment` with the weight-for-age path inert.
-}
assess : Person -> Maybe MuacInCm -> Maybe (EverySet ChildNutritionSign) -> List NutritionAssessment
assess child muacValue nutritionValue =
    generateNutritionAssessment
        currentDate
        ZScore.Model.emptyModel
        childId
        muacValue
        nutritionValue
        Nothing
        False
        (dbWithChild child)


generateNutritionAssessmentMuacTest : Test
generateNutritionAssessmentMuacTest =
    let
        -- A 12-month-old so neither the under-6mo nor weight paths interfere.
        child =
            childAgedMonths 12
    in
    describe "generateNutritionAssessment - MUAC path (severe <= 11.5, moderate 11.5-12.5, normal > 12.5)"
        [ test "MUAC 11.0 (severe) -> AssesmentAcuteMalnutritionSevere" <|
            \_ ->
                assess child (Just (MuacInCm 11.0)) Nothing
                    |> List.member AssesmentAcuteMalnutritionSevere
                    |> Expect.equal True
        , test "MUAC 12.0 (moderate) -> AssesmentAcuteMalnutritionModerate" <|
            \_ ->
                assess child (Just (MuacInCm 12.0)) Nothing
                    |> List.member AssesmentAcuteMalnutritionModerate
                    |> Expect.equal True
        , test "MUAC 13.0 (normal) -> not severe" <|
            \_ ->
                assess child (Just (MuacInCm 13.0)) Nothing
                    |> List.member AssesmentAcuteMalnutritionSevere
                    |> Expect.equal False
        , test "MUAC 13.0 (normal) -> not moderate" <|
            \_ ->
                assess child (Just (MuacInCm 13.0)) Nothing
                    |> List.member AssesmentAcuteMalnutritionModerate
                    |> Expect.equal False
        ]


generateNutritionAssessmentSignsTest : Test
generateNutritionAssessmentSignsTest =
    let
        -- Under 6 months, with no MUAC and no weight, the nutrition-signs path
        -- lists all danger signs (everything except NormalChildNutrition).
        -- Edema is a danger sign.
        child =
            childAgedMonths 3
    in
    describe "generateNutritionAssessment - nutrition-signs path (child under 6mo)"
        [ test "danger sign (Edema) -> AssesmentMalnutritionSigns [Edema]" <|
            \_ ->
                assess child Nothing (Just (EverySet.singleton Edema))
                    |> List.member (AssesmentMalnutritionSigns [ Edema ])
                    |> Expect.equal True
        ]



-- PART 3 — resolveLatestValue
--
-- The "previous value" reference shown next to height/MUAC/weight/head-
-- circumference inputs must be the MOST RECENT measurement before today.
-- Selection must not depend on the input list being pre-sorted: head
-- circumference was concatenated oldest-first, and the old `List.head`-only
-- selection showed the oldest value. resolveLatestValue sorts internally.


resolveLatestValueTest : Test
resolveLatestValueTest =
    describe "resolveLatestValue (most recent value strictly before currentDate; order-independent)"
        [ test "picks the most recent value when the list is oldest-first (reproduces the head-circumference bug)" <|
            \_ ->
                resolveLatestValue currentDate
                    [ ( Date.fromCalendarDate 2020 Time.Jan 1, 100 )
                    , ( Date.fromCalendarDate 2020 Time.Mar 1, 200 )
                    , ( Date.fromCalendarDate 2020 Time.May 1, 300 )
                    ]
                    |> Expect.equal (Just 300)
        , test "picks the most recent value regardless of input order" <|
            \_ ->
                resolveLatestValue currentDate
                    [ ( Date.fromCalendarDate 2020 Time.Mar 1, 200 )
                    , ( Date.fromCalendarDate 2020 Time.May 1, 300 )
                    , ( Date.fromCalendarDate 2020 Time.Jan 1, 100 )
                    ]
                    |> Expect.equal (Just 300)
        , test "ignores measurements dated on or after currentDate" <|
            \_ ->
                resolveLatestValue currentDate
                    [ ( Date.fromCalendarDate 2020 Time.Apr 1, 200 )
                    , ( Date.fromCalendarDate 2020 Time.May 15, 300 )
                    , ( Date.fromCalendarDate 2020 Time.Jun 1, 999 )
                    , ( Date.fromCalendarDate 2020 Time.Jul 1, 888 )
                    ]
                    |> Expect.equal (Just 300)
        , test "returns Nothing for an empty list" <|
            \_ ->
                let
                    noMeasurements : List ( NominalDate, Int )
                    noMeasurements =
                        []
                in
                resolveLatestValue currentDate noMeasurements
                    |> Expect.equal Nothing
        , test "returns Nothing when every measurement is dated on or after currentDate" <|
            \_ ->
                resolveLatestValue currentDate
                    [ ( Date.fromCalendarDate 2020 Time.Jun 1, 999 )
                    , ( Date.fromCalendarDate 2020 Time.Aug 1, 888 )
                    ]
                    |> Expect.equal Nothing
        ]



-- DUPLICATE PARTICIPANTS
--
-- A child should have one nutrition participant, but some have two. Each one
-- holds part of the history, so readers must take encounters from both.


participantA : IndividualEncounterParticipantId
participantA =
    toEntityUuid "participant-a"


participantB : IndividualEncounterParticipantId
participantB =
    toEntityUuid "participant-b"


{-| What each participant holds: its start date, its one encounter, and the
date and kilograms of the weight taken there.
-}
participantData : IndividualEncounterParticipantId -> { startDate : NominalDate, encounterId : NutritionEncounterId, weighedOn : NominalDate, kilograms : Float }
participantData id =
    if id == participantA then
        { startDate = Date.fromCalendarDate 2020 Time.Jan 1
        , encounterId = toEntityUuid "encounter-a"
        , weighedOn = Date.fromCalendarDate 2020 Time.Mar 1
        , kilograms = 6
        }

    else
        { startDate = Date.fromCalendarDate 2020 Time.Feb 1
        , encounterId = toEntityUuid "encounter-b"
        , weighedOn = Date.fromCalendarDate 2020 Time.May 1
        , kilograms = 7
        }


{-| A child with nutrition participants A (older, 6 kg on 2020-03-01) and B
(newer, 7 kg on 2020-05-01). The list order is their order in the cache.
-}
dbWithParticipants : List IndividualEncounterParticipantId -> ModelIndexedDb
dbWithParticipants participantsIds =
    let
        participant id =
            emptyIndividualEncounterParticipant (participantData id).startDate childId NutritionEncounter (toEntityUuid "health-center")

        forEach toEntry =
            Dict.fromList (List.map toEntry participantsIds)
    in
    { emptyModelIndexedDb
        | individualParticipantsByPerson =
            Dict.singleton childId (Success <| forEach (\id -> ( id, participant id )))
        , individualParticipants =
            forEach (\id -> ( id, Success <| participant id ))
        , nutritionEncountersByParticipant =
            forEach
                (\id ->
                    ( id
                    , Success <|
                        Dict.singleton (participantData id).encounterId
                            (emptyNutritionEncounter id (participantData id).weighedOn NutritionEncounterNurse Nothing)
                    )
                )
        , nutritionMeasurements =
            forEach (\id -> ( (participantData id).encounterId, Success <| measurementsWithWeight id ))
    }


measurementsWithWeight : IndividualEncounterParticipantId -> NutritionMeasurements
measurementsWithWeight id =
    let
        data =
            participantData id
    in
    { muac = Nothing
    , height = Nothing
    , nutrition = Nothing
    , photo = Nothing
    , weight =
        Just
            ( toEntityUuid ("weight-" ++ fromEntityUuid id)
            , { dateMeasured = data.weighedOn
              , nurse = Nothing
              , healthCenter = Nothing
              , participantId = childId
              , deleted = False
              , encounterId = Just data.encounterId
              , value = WeightInKg data.kilograms
              }
            )
    , sendToHC = Nothing
    , healthEducation = Nothing
    , contributingFactors = Nothing
    , followUp = Nothing
    , ncda = Nothing
    }


duplicateParticipantsTest : Test
duplicateParticipantsTest =
    describe "A child with two nutrition participants"
        [ test "the weight history holds the weights of both participants" <|
            \_ ->
                resolveAllWeightMeasurementsForChild childId (dbWithParticipants [ participantA, participantB ])
                    |> Expect.equal
                        [ ( Date.fromCalendarDate 2020 Time.May 1, 7 )
                        , ( Date.fromCalendarDate 2020 Time.Mar 1, 6 )
                        ]
        , test "the weight history does not depend on the order of the participants" <|
            \_ ->
                resolveAllWeightMeasurementsForChild childId (dbWithParticipants [ participantB, participantA ])
                    |> Expect.equal
                        [ ( Date.fromCalendarDate 2020 Time.May 1, 7 )
                        , ( Date.fromCalendarDate 2020 Time.Mar 1, 6 )
                        ]
        , test "new encounters go on the oldest participant, whatever the order" <|
            \_ ->
                [ dbWithParticipants [ participantA, participantB ]
                , dbWithParticipants [ participantB, participantA ]
                ]
                    |> List.map (resolveIndividualParticipantForPerson childId NutritionEncounter)
                    |> Expect.equal [ Just participantA, Just participantA ]
        , test "a participant's duplicates are the other participants of the same type" <|
            \_ ->
                resolveIndividualParticipantWithDuplicates participantB (dbWithParticipants [ participantA, participantB ])
                    |> Expect.equal [ participantB, participantA ]
        , test "a participant whose person is not loaded stands alone" <|
            \_ ->
                resolveIndividualParticipantWithDuplicates participantB emptyModelIndexedDb
                    |> Expect.equal [ participantB ]
        ]


all : Test
all =
    describe "Nutrition assessment tests"
        [ zScoreWeightForAgeSevereTest
        , zScoreWeightForAgeModerateUnderSixMonthsTest
        , zScoreWeightForAgeModerateSixMonthsPlusTest
        , generateNutritionAssessmentMuacTest
        , generateNutritionAssessmentSignsTest
        , resolveLatestValueTest
        , duplicateParticipantsTest
        , previousVisitTests
        , consecutiveWeightLossWeighedTwiceTodayTests
        , moderateUnderweightTests
        , earlierDayWithTwoWeightsTests
        , editedOlderEncounterTests
        , wellChildAssessedAsTodayTests
        , addEarlierVisitsTests
        , previousMeasurementFromEarlierVisitsTests
        ]



-- THE PREVIOUS VISIT
--
-- The assessment by weight compares the current visit's weight with the
-- child's earlier visits: individual Nutrition encounters and group sessions.
-- A child can be weighed twice on one day (a group session and a Nutrition
-- encounter, or two of either). Each test below stores the child's weights,
-- including the current visit's own weight, the way the app stores them, and
-- passes the current visit's weight and date to generateNutritionAssessment.
--
-- With `linearWeightForAgeZScores` the z-score is the weight minus 10:
-- 7.5 kg is moderate underweight, 8.5 kg normal, 6.5 kg severe underweight.
-- Consecutive weight loss needs no z-scores, so those tests pass an empty
-- ZScore model.


march1 : NominalDate
march1 =
    Date.fromCalendarDate 2020 Time.Mar 1


april1 : NominalDate
april1 =
    Date.fromCalendarDate 2020 Time.Apr 1


may1 : NominalDate
may1 =
    Date.fromCalendarDate 2020 Time.May 1


{-| Weights taken at Nutrition encounters, group sessions and Well Child
encounters, named after the visit they belong to.
-}
nutritionWeight : String -> NominalDate -> Float -> ChildWeight
nutritionWeight =
    childWeight NutritionEncounterWeight


groupWeight : String -> NominalDate -> Float -> ChildWeight
groupWeight =
    childWeight GroupSessionWeight


wellChildWeight : String -> NominalDate -> Float -> ChildWeight
wellChildWeight =
    childWeight WellChildEncounterWeight


{-| The assessment of a visit dated `visitDate` with weight `kilograms`, by
a Nutrition encounter or a group session (they compare with earlier
visits), for a child whose stored weights are `weights`.
-}
assessVisit : ZScore.Model.Model -> Person -> NominalDate -> Float -> List ChildWeight -> List NutritionAssessment
assessVisit zscores child visitDate kilograms weights =
    generateNutritionAssessment visitDate
        zscores
        childId
        Nothing
        Nothing
        (Just kilograms)
        True
        (dbWithChildWeights childId child weights)


{-| `assessVisit` for a visit of today, `currentDate`.
-}
assessToday : ZScore.Model.Model -> Person -> Float -> List ChildWeight -> List NutritionAssessment
assessToday zscores child =
    assessVisit zscores child currentDate


{-| Whether `assessment` is among `assessments`, naming both when it fails.
-}
expectMember : NutritionAssessment -> List NutritionAssessment -> Expect.Expectation
expectMember =
    expectMembership True


expectNotMember : NutritionAssessment -> List NutritionAssessment -> Expect.Expectation
expectNotMember =
    expectMembership False


expectMembership : Bool -> NutritionAssessment -> List NutritionAssessment -> Expect.Expectation
expectMembership expected assessment assessments =
    List.member assessment assessments
        |> Expect.equal expected
        |> Expect.onFail
            ((if expected then
                "Expected "

              else
                "Expected no "
             )
                ++ nutritionAssessmentToString assessment
                ++ " in ["
                ++ String.join ", " (List.map nutritionAssessmentToString assessments)
                ++ "]"
            )


previousVisitTests : Test
previousVisitTests =
    let
        child =
            childAgedMonths 12
    in
    describe "The previous visit is the child's last visit on an earlier day"
        [ -- A group session today, assessing its 7.5 kg. The child was also
          -- weighed 8.5 kg in a Nutrition encounter today. The last earlier
          -- day, May 1, was 7.5 kg: two moderate visits in a row.
          test "The previous visit is the child's last visit on an earlier day, never another weight from the same day" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ nutritionWeight "may-1" may1 7.5
                    , groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectMember AssesmentUnderweightModerate
        , -- The other way round: a Nutrition encounter today assessing its
          -- 7.5 kg, after a 7.5 kg group session the same day. The last
          -- earlier day, May 1, was a normal 8.5 kg.
          test "a moderate weight from a group session earlier the same day is not the previous visit of a Nutrition encounter" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ nutritionWeight "may-1" may1 8.5
                    , groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- Two Nutrition encounters today, both 7.5 kg; May 1 was normal.
          test "another Nutrition encounter the same day is not the previous visit" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ nutritionWeight "may-1" may1 8.5
                    , nutritionWeight "encounter-today-1" currentDate 7.5
                    , nutritionWeight "encounter-today-2" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- Only the last earlier day counts: May 1 was normal, April 1
          -- moderate. Today's second weight is moderate too.
          test "the previous visit is the last earlier day, not an older one" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ nutritionWeight "april-1" april1 7.5
                    , nutritionWeight "may-1" may1 8.5
                    , groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- Weights from Well Child encounters are not compared with: the
          -- moderate Well Child weight of May 1 is skipped, and the last
          -- Nutrition visit, April 1, was normal.
          test "a Well Child weight on an earlier day is not the previous visit" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ nutritionWeight "april-1" april1 8.5
                    , wellChildWeight "well-child-may-1" may1 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        ]


consecutiveWeightLossWeighedTwiceTodayTests : Test
consecutiveWeightLossWeighedTwiceTodayTests =
    let
        child =
            childAgedMonths 12

        -- Three earlier Nutrition visits, each 0.5 kg lighter than the one
        -- before.
        threeEarlierVisits =
            [ nutritionWeight "march-1" march1 10.0
            , nutritionWeight "april-1" april1 9.5
            , nutritionWeight "may-1" may1 9.0
            ]

        assessWithoutZScores =
            assessToday ZScore.Model.emptyModel
    in
    describe "Consecutive weight loss when the child is weighed twice on the current day"
        [ -- The defect as reported: a group session, then a Nutrition
          -- encounter, the same day, both 0.5 kg lighter again.
          test "A child with three consecutive losses of 0.5 kg or more is assessed with consecutive weight loss also when weighed twice on the current day" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    (threeEarlierVisits
                        ++ [ groupWeight "session-today" currentDate 8.5
                           , nutritionWeight "encounter-today" currentDate 8.5
                           ]
                    )
                    |> expectMember AssesmentConsecutiveWeightLoss
        , test "consecutive weight loss is assessed when weighed at two Nutrition encounters on the current day" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    (threeEarlierVisits
                        ++ [ nutritionWeight "encounter-today-1" currentDate 8.5
                           , nutritionWeight "encounter-today-2" currentDate 8.5
                           ]
                    )
                    |> expectMember AssesmentConsecutiveWeightLoss
        , test "consecutive weight loss is assessed when weighed at two group sessions on the current day" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    (threeEarlierVisits
                        ++ [ groupWeight "session-today-1" currentDate 8.5
                           , groupWeight "session-today-2" currentDate 8.5
                           ]
                    )
                    |> expectMember AssesmentConsecutiveWeightLoss
        , test "consecutive weight loss is assessed when weighed once on the current day" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    (threeEarlierVisits ++ [ nutritionWeight "encounter-today" currentDate 8.5 ])
                    |> expectMember AssesmentConsecutiveWeightLoss
        , -- April 1 to May 1 lost only 0.4 kg.
          test "no consecutive weight loss when one of the three losses is under 0.5 kg" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    [ nutritionWeight "march-1" march1 10.0
                    , nutritionWeight "april-1" april1 9.5
                    , nutritionWeight "may-1" may1 9.1
                    , groupWeight "session-today" currentDate 8.5
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        , -- Two earlier visits and two weights today make four weights but
          -- only three visits: not enough to tell three losses.
          test "no consecutive weight loss from two earlier visits and two weights on the current day" <|
            \_ ->
                assessWithoutZScores child
                    8.5
                    [ nutritionWeight "april-1" april1 9.5
                    , nutritionWeight "may-1" may1 9.0
                    , groupWeight "session-today" currentDate 8.0
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        , test "no consecutive weight loss for a child under 6 months" <|
            \_ ->
                assessWithoutZScores (childAgedMonths 5)
                    8.5
                    (threeEarlierVisits
                        ++ [ groupWeight "session-today" currentDate 8.5
                           , nutritionWeight "encounter-today" currentDate 8.5
                           ]
                    )
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        ]


moderateUnderweightTests : Test
moderateUnderweightTests =
    let
        child =
            childAgedMonths 12

        assessWithZScores =
            assessToday linearWeightForAgeZScores
    in
    describe "Moderate underweight for a child of 6 months or more"
        [ -- A first visit: both of today's weights are moderate, and there is
          -- no earlier day.
          test "A moderate underweight assessment needs the current weight and the last earlier day's weight both to be moderate" <|
            \_ ->
                assessWithZScores child
                    7.5
                    [ groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- The group session is assessed; May 1 was a group session too.
          test "moderate underweight when the current weight and the last earlier day's weight are both moderate, with a normal second weight today" <|
            \_ ->
                assessWithZScores child
                    7.5
                    [ groupWeight "session-may-1" may1 7.5
                    , groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectMember AssesmentUnderweightModerate
        , test "moderate underweight when the current weight and the last earlier day's weight are both moderate" <|
            \_ ->
                assessWithZScores child
                    7.5
                    [ nutritionWeight "may-1" may1 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectMember AssesmentUnderweightModerate
        , test "no moderate underweight when only the last earlier day's weight is moderate" <|
            \_ ->
                assessWithZScores child
                    8.5
                    [ nutritionWeight "may-1" may1 7.5
                    , groupWeight "session-today" currentDate 7.5
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , test "no moderate underweight when the last earlier day's weight was severe" <|
            \_ ->
                assessWithZScores child
                    7.5
                    [ nutritionWeight "may-1" may1 6.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , test "a severe current weight is severe underweight whatever the earlier days" <|
            \_ ->
                assessWithZScores child
                    6.5
                    [ nutritionWeight "may-1" may1 8.5
                    , groupWeight "session-today" currentDate 6.5
                    , nutritionWeight "encounter-today" currentDate 6.5
                    ]
                    |> expectMember AssesmentUnderweightSevere
        , -- Under 6 months the current weight alone decides.
          test "a child under 6 months with a moderate current weight is moderate underweight on a first visit" <|
            \_ ->
                assessWithZScores (childAgedMonths 5)
                    7.5
                    [ nutritionWeight "encounter-today" currentDate 7.5 ]
                    |> expectMember AssesmentUnderweightModerate
        ]


earlierDayWithTwoWeightsTests : Test
earlierDayWithTwoWeightsTests =
    let
        child =
            childAgedMonths 12
    in
    describe "An earlier day with two weights"
        [ -- May 1 had a normal group-session weight and a moderate Nutrition
          -- encounter weight. Today's Nutrition encounter is moderate.
          test "When an earlier day has two weights, the Nutrition encounter's weight counts for that day" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ groupWeight "session-may-1" may1 8.5
                    , nutritionWeight "encounter-may-1" may1 7.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectMember AssesmentUnderweightModerate
        , -- The other way round: the group session of May 1 was moderate, the
          -- Nutrition encounter of May 1 normal.
          test "when an earlier day has two weights, a moderate group-session weight does not count for that day" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ groupWeight "session-may-1" may1 7.5
                    , nutritionWeight "encounter-may-1" may1 8.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- By the Nutrition encounter weights, March 1 to today lost
          -- 0.5 kg at each visit. May 1's group-session weight, 9.8 kg, would
          -- make it a loss of only 0.2 kg from April 1.
          test "when an earlier day has two weights, the Nutrition encounter's weight counts for that day in the consecutive weight loss check" <|
            \_ ->
                assessToday ZScore.Model.emptyModel
                    child
                    9.0
                    [ nutritionWeight "march-1" march1 10.5
                    , nutritionWeight "april-1" april1 10.0
                    , groupWeight "session-may-1" may1 9.8
                    , nutritionWeight "encounter-may-1" may1 9.5
                    , nutritionWeight "encounter-today" currentDate 9.0
                    ]
                    |> expectMember AssesmentConsecutiveWeightLoss
        , -- Each visit 0.5 kg lighter; May 1 was weighed twice, 9.0 kg both
          -- times.
          test "An earlier day with two weights counts as one visit in the consecutive weight loss check" <|
            \_ ->
                assessToday ZScore.Model.emptyModel
                    child
                    8.5
                    [ nutritionWeight "march-1" march1 10.0
                    , nutritionWeight "april-1" april1 9.5
                    , groupWeight "session-may-1" may1 9.0
                    , nutritionWeight "encounter-may-1" may1 9.0
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectMember AssesmentConsecutiveWeightLoss
        , -- April 1, May 1 (weighed twice) and today: four weights, three
          -- visits, so three losses cannot be told.
          test "an earlier day with two weights does not make up a fourth visit" <|
            \_ ->
                assessToday ZScore.Model.emptyModel
                    child
                    8.5
                    [ nutritionWeight "april-1" april1 10.0
                    , groupWeight "session-may-1" may1 9.0
                    , nutritionWeight "encounter-may-1" may1 9.5
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        ]


editedOlderEncounterTests : Test
editedOlderEncounterTests =
    let
        child =
            childAgedMonths 12

        -- The April 1 Nutrition encounter's weight, saved again today.
        editedOnApril1 kilograms =
            let
                weight =
                    nutritionWeight "encounter-april-1" april1 kilograms
            in
            { weight | savedOn = currentDate }
    in
    describe "A weight edited on an older Nutrition encounter"
        [ -- March 1 was moderate, May 1 (after the edited encounter) normal.
          test "A weight edited on an older Nutrition encounter is compared with the visits before that encounter" <|
            \_ ->
                assessVisit linearWeightForAgeZScores
                    child
                    april1
                    7.5
                    [ nutritionWeight "march-1" march1 7.5
                    , editedOnApril1 7.5
                    , nutritionWeight "may-1" may1 8.5
                    ]
                    |> expectMember AssesmentUnderweightModerate
        , -- January 1 to April 1 lost 0.5 kg at each visit; May 1, after the
          -- edited encounter, put weight back on.
          test "a weight edited on an older Nutrition encounter is checked for consecutive weight loss against the visits before that encounter" <|
            \_ ->
                assessVisit ZScore.Model.emptyModel
                    child
                    april1
                    9.0
                    [ nutritionWeight "january-1" (Date.fromCalendarDate 2020 Time.Jan 1) 10.5
                    , nutritionWeight "february-1" (Date.fromCalendarDate 2020 Time.Feb 1) 10.0
                    , nutritionWeight "march-1" march1 9.5
                    , editedOnApril1 9.0
                    , nutritionWeight "may-1" may1 9.6
                    ]
                    |> expectMember AssesmentConsecutiveWeightLoss
        , -- The child, born November 1 2019, was 5 months old on April 1 and
          -- is 7 months old today. Under 6 months the moderate current
          -- weight alone is moderate underweight.
          test "A weight edited on an older Nutrition encounter is assessed with the child's age taken on that encounter's day" <|
            \_ ->
                assessVisit linearWeightForAgeZScores
                    (testChild (Date.fromCalendarDate 2019 Time.Nov 1))
                    april1
                    7.5
                    [ editedOnApril1 7.5 ]
                    |> expectMember AssesmentUnderweightModerate
        , -- Today's visit: the April 1 weight was edited today, but it belongs
          -- to April 1. The last earlier day is May 1, normal.
          test "a weight edited today on an older Nutrition encounter is not a same-day weight of today's visit" <|
            \_ ->
                assessToday linearWeightForAgeZScores
                    child
                    7.5
                    [ editedOnApril1 7.5
                    , nutritionWeight "may-1" may1 8.5
                    , nutritionWeight "encounter-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , -- February 1 to today lost 0.5 kg at each visit, counting the
          -- April 1 weight that was edited today on April 1.
          test "a weight edited today on an older Nutrition encounter counts as that encounter's visit in today's consecutive weight loss check" <|
            \_ ->
                assessToday ZScore.Model.emptyModel
                    child
                    8.5
                    [ nutritionWeight "february-1" (Date.fromCalendarDate 2020 Time.Feb 1) 10.5
                    , nutritionWeight "march-1" march1 10.0
                    , editedOnApril1 9.5
                    , nutritionWeight "may-1" may1 9.0
                    , nutritionWeight "encounter-today" currentDate 8.5
                    ]
                    |> expectMember AssesmentConsecutiveWeightLoss
        ]


{-| Well Child encounters do not compare with earlier visits: the `Bool` is
False.
-}
wellChildAssessedAsTodayTests : Test
wellChildAssessedAsTodayTests =
    let
        assessWellChild child kilograms weights =
            generateNutritionAssessment currentDate
                linearWeightForAgeZScores
                childId
                Nothing
                Nothing
                (Just kilograms)
                False
                (dbWithChildWeights childId child weights)
    in
    describe "Well Child encounters are assessed as today"
        [ -- A 12-month-old with a moderate weight on May 1 and today.
          test "Well Child encounters are assessed as today: a moderate weight is not compared with earlier visits" <|
            \_ ->
                assessWellChild (childAgedMonths 12)
                    7.5
                    [ nutritionWeight "may-1" may1 7.5
                    , wellChildWeight "well-child-may-1" may1 7.5
                    , wellChildWeight "well-child-today" currentDate 7.5
                    ]
                    |> expectNotMember AssesmentUnderweightModerate
        , test "a Well Child encounter does not assess consecutive weight loss" <|
            \_ ->
                assessWellChild (childAgedMonths 12)
                    8.5
                    [ nutritionWeight "march-1" march1 10.0
                    , nutritionWeight "april-1" april1 9.5
                    , nutritionWeight "may-1" may1 9.0
                    , wellChildWeight "well-child-today" currentDate 8.5
                    ]
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        , test "a Well Child encounter assesses severe underweight from the current weight" <|
            \_ ->
                assessWellChild (childAgedMonths 12)
                    6.5
                    [ wellChildWeight "well-child-today" currentDate 6.5 ]
                    |> expectMember AssesmentUnderweightSevere
        , test "a Well Child encounter assesses moderate underweight from the current weight for a child under 6 months" <|
            \_ ->
                assessWellChild (childAgedMonths 5)
                    7.5
                    [ wellChildWeight "well-child-today" currentDate 7.5 ]
                    |> expectMember AssesmentUnderweightModerate
        ]


{-| Adding the values of visits made outside E-Heza to those measured in E-Heza.
The order within a list is not checked, since the latest value is found by date.
-}
addEarlierVisitsTests : Test
addEarlierVisitsTests =
    let
        inEHeza =
            { heights = [ ( may1, 60 ) ]
            , muacs = [ ( may1, 13 ) ]
            , weights = [ ( may1, 6 ) ]
            , headCircumferences = [ ( may1, 40 ) ]
            }

        byDate =
            List.sortBy (Tuple.first >> Date.toRataDie)

        added visits =
            addEarlierVisits visits inEHeza
                |> (\set ->
                        { heights = byDate set.heights
                        , muacs = byDate set.muacs
                        , weights = byDate set.weights
                        , headCircumferences = byDate set.headCircumferences
                        }
                   )
    in
    describe "adding earlier visits to the previous measurements"
        [ test "with no earlier visits nothing changes" <|
            \_ -> added [] |> Expect.equal inEHeza
        , test "weight, length and head circumference are added with the visit's date, and MUAC is not affected" <|
            \_ ->
                added [ earlierVisit march1 (Just 4) (Just 52) (Just 36) ]
                    |> Expect.equal
                        { heights = [ ( march1, 52 ), ( may1, 60 ) ]
                        , muacs = [ ( may1, 13 ) ]
                        , weights = [ ( march1, 4 ), ( may1, 6 ) ]
                        , headCircumferences = [ ( march1, 36 ), ( may1, 40 ) ]
                        }
        , test "a value not taken at the visit is not added" <|
            \_ ->
                added
                    [ earlierVisit march1 (Just 4) Nothing Nothing
                    , earlierVisit april1 Nothing Nothing (Just 38)
                    ]
                    |> Expect.equal
                        { heights = [ ( may1, 60 ) ]
                        , muacs = [ ( may1, 13 ) ]
                        , weights = [ ( march1, 4 ), ( may1, 6 ) ]
                        , headCircumferences = [ ( april1, 38 ), ( may1, 40 ) ]
                        }
        ]


{-| The previous measurement shown to the nurse during a Standard Pediatric
Visit made today, for a child who also had visits outside E-Heza.
-}
previousMeasurementFromEarlierVisitsTests : Test
previousMeasurementFromEarlierVisitsTests =
    let
        child =
            testChild (Date.fromCalendarDate 2020 Time.Feb 15)

        withRecord id savedOn visits measurements =
            { measurements | earlierVisits = Just (earlierVisitsRecord id savedOn visits) }

        measured date weight height headCircumference =
            { emptyWellChildMeasurements
                | weight = wrapMeasurement date (WeightInKg weight)
                , height = wrapMeasurement date (HeightInCm height)
                , headCircumference =
                    wrapMeasurement date
                        { headCircumference = HeadCircumferenceInCm headCircumference
                        , notes = EverySet.singleton NoMeasurementNotes
                        }
            }

        previousAt site visits weights =
            dbWithWellChildVisits childId child visits weights
                |> resolvePreviousValuesSetForChild currentDate site childId

        previous =
            previousAt SiteRwanda

        -- Today's visit holds the record, saved today.
        todayWith visits =
            ( "today", currentDate, withRecord "record" currentDate visits emptyWellChildMeasurements )

        values weight height headCircumference =
            { height = height, muac = Nothing, weight = weight, headCircumference = headCircumference }

        fullVisit date =
            earlierVisit date (Just 5) (Just 55) (Just 37)
    in
    describe "The most recent earlier value is shown as the previous measurement"
        [ test "at the first visit in E-Heza, for weight, length and head circumference" <|
            \_ ->
                previous
                    [ todayWith
                        [ earlierVisit march1 (Just 4) (Just 52) (Just 36)
                        , earlierVisit april1 (Just 5) (Just 55) (Just 37)
                        ]
                    ]
                    []
                    |> Expect.equal (values (Just 5) (Just 55) (Just 37))
        , test "whatever the order in storage" <|
            \_ ->
                previous
                    [ todayWith
                        [ earlierVisit april1 (Just 5) (Just 55) (Just 37)
                        , earlierVisit may1 (Just 6) (Just 58) (Just 39)
                        , earlierVisit march1 (Just 4) (Just 52) (Just 36)
                        ]
                    ]
                    []
                    |> Expect.equal (values (Just 6) (Just 58) (Just 39))
        , test "each measurement comes from the last visit where it was taken" <|
            \_ ->
                previous
                    [ todayWith
                        [ earlierVisit march1 (Just 4) (Just 52) (Just 36)
                        , earlierVisit april1 (Just 5) (Just 55) Nothing
                        , earlierVisit may1 (Just 6) Nothing Nothing
                        ]
                    ]
                    []
                    |> Expect.equal (values (Just 6) (Just 55) (Just 36))
        , test "a measurement never taken has no previous value" <|
            \_ ->
                previous [ todayWith [ earlierVisit may1 (Just 6) Nothing Nothing ] ] []
                    |> Expect.equal (values (Just 6) Nothing Nothing)
        , test "today's own measurements are not shown as the previous ones" <|
            \_ ->
                previous
                    [ ( "today"
                      , currentDate
                      , measured currentDate 7 62 41
                            |> withRecord "record" currentDate [ fullVisit april1 ]
                      )
                    ]
                    []
                    |> Expect.equal (values (Just 5) (Just 55) (Just 37))
        , test "at a later visit, from the record saved at the first one" <|
            \_ ->
                -- The first visit in E-Heza took no measurements itself.
                previous
                    [ ( "first", may1, withRecord "record" may1 [ fullVisit april1 ] emptyWellChildMeasurements )
                    , ( "today", currentDate, emptyWellChildMeasurements )
                    ]
                    []
                    |> Expect.equal (values (Just 5) (Just 55) (Just 37))
        , test "a more recent value measured in E-Heza is shown instead" <|
            \_ ->
                previous
                    [ ( "first", may1, measured may1 6 58 39 |> withRecord "record" may1 [ fullVisit april1 ] ) ]
                    []
                    |> Expect.equal (values (Just 6) (Just 58) (Just 39))
        , test "an older value measured in E-Heza is not" <|
            \_ ->
                previous
                    [ ( "first", march1, measured march1 4 52 36 )
                    , todayWith [ fullVisit april1 ]
                    ]
                    []
                    |> Expect.equal (values (Just 5) (Just 55) (Just 37))
        , test "from two records, the most recent of all their visits" <|
            \_ ->
                previous
                    [ ( "first", may1, withRecord "a" may1 [ earlierVisit march1 (Just 4) (Just 52) (Just 36) ] emptyWellChildMeasurements )
                    , ( "today", currentDate, withRecord "b" currentDate [ earlierVisit april1 (Just 5) Nothing Nothing ] emptyWellChildMeasurements )
                    ]
                    []
                    |> Expect.equal (values (Just 5) (Just 52) (Just 36))
        , describe "on the same date, the value measured in E-Heza is shown"
            [ test "at a Well Child encounter" <|
                \_ ->
                    previous
                        [ ( "first", april1, measured april1 5.5 56 38 )
                        , todayWith [ earlierVisit march1 (Just 4) (Just 52) (Just 36), fullVisit april1 ]
                        ]
                        []
                        |> Expect.equal (values (Just 5.5) (Just 56) (Just 38))
            , test "at a Nutrition encounter, and the values not taken there come from the earlier visit" <|
                \_ ->
                    previous [ todayWith [ fullVisit april1 ] ] [ nutritionWeight "nutrition" april1 5.5 ]
                        |> Expect.equal (values (Just 5.5) (Just 55) (Just 37))
            , test "at a group session, and the values not taken there come from the earlier visit" <|
                \_ ->
                    previous [ todayWith [ fullVisit april1 ] ] [ groupWeight "group" april1 5.5 ]
                        |> Expect.equal (values (Just 5.5) (Just 55) (Just 37))
            , test "but a head circumference that was not taken in E-Heza does not hide the earlier visit's" <|
                \_ ->
                    -- "Not taken" is stored as 0 cm with a note.
                    previous
                        [ ( "first"
                          , april1
                          , { emptyWellChildMeasurements
                                | headCircumference =
                                    wrapMeasurement april1
                                        { headCircumference = HeadCircumferenceInCm 0, notes = EverySet.singleton NoteNotTaken }
                            }
                          )
                        , todayWith [ fullVisit april1 ]
                        ]
                        []
                        |> .headCircumference
                        |> Expect.equal (Just 37)
            ]
        , test "the previous MUAC is still the one measured in E-Heza, in the unit of the site" <|
            \_ ->
                [ SiteRwanda, SiteBurundi ]
                    |> List.map
                        (\site ->
                            previousAt site
                                [ ( "first", march1, { emptyWellChildMeasurements | muac = wrapMeasurement march1 (MuacInCm 12.5) } )
                                , todayWith [ fullVisit april1 ]
                                ]
                                []
                                |> .muac
                        )
                    |> Expect.equal [ Just 12.5, Just 125 ]
        , test "with no earlier visits, the previous values are those measured in E-Heza" <|
            \_ ->
                previous [ ( "first", march1, measured march1 4 52 36 ), todayWith [] ] []
                    |> Expect.equal (values (Just 4) (Just 52) (Just 36))
        , test "earlier visits do not take part in the malnutrition check" <|
            \_ ->
                -- Three losses of 0.6 kg in a row, had these been weights the
                -- check compares with.
                dbWithWellChildVisits childId
                    (childAgedMonths 12)
                    [ todayWith
                        [ earlierVisit march1 (Just 11.8) Nothing Nothing
                        , earlierVisit april1 (Just 11.2) Nothing Nothing
                        , earlierVisit may1 (Just 10.6) Nothing Nothing
                        ]
                    ]
                    []
                    |> generateNutritionAssessment currentDate ZScore.Model.emptyModel childId Nothing Nothing (Just 10) True
                    |> expectNotMember AssesmentConsecutiveWeightLoss
        , test "earlier visits are not among the weights that set the RUTF sachets per day" <|
            \_ ->
                dbWithWellChildVisits childId
                    child
                    [ ( "first", march1, measured march1 4 52 36 ), todayWith [ fullVisit april1 ] ]
                    []
                    |> resolveAllWeightMeasurementsForChild childId
                    |> Expect.equal [ ( march1, 4 ) ]
        ]

module Pages.Nutrition.Activity.Test exposing (all)

import App.Model
import AssocList as Dict
import Backend.Entities exposing (..)
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( ChildNutritionSign(..)
        , HeightInCm(..)
        , MuacInCm(..)
        , NutritionAssessment(..)
        , NutritionHeight
        , NutritionWeight
        , SkippedForm(..)
        , WeightInKg(..)
        )
import Backend.Model exposing (emptyModelIndexedDb)
import Backend.NutritionEncounter.Model exposing (NutritionEncounterType(..))
import Date
import EverySet exposing (EverySet)
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate)
import Measurement.Model exposing (RangedMeasurement(..), emptyHeightForm, emptyMuacForm, emptyWeightForm)
import Pages.Nutrition.Activity.Model exposing (Msg(..), emptyModel)
import Pages.Nutrition.Activity.Update exposing (update)
import Pages.Nutrition.Activity.Utils exposing (generateNutritionAssessment, nutritionAssessmentRewrites)
import Pages.Nutrition.Encounter.Utils exposing (generateAssembledData)
import Pages.Page exposing (Page(..), UserPage(..))
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (EntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import TestFixtures
    exposing
        ( WeightPlace(..)
        , childWeight
        , dbWithChildWeights
        , emptyNutritionAssessmentVisit
        , emptyNutritionMeasurements
        , followUpRecordId
        , followUpRewritten
        , linearWeightForAgeZScores
        , rewritesOutcome
        , signsRecordId
        , signsRewritten
        , testChild
        , testParticipant
        , visitFollowUpValue
        , visitSignsValue
        , wrapMeasurement
        , wrapMeasurementWithId
        )
import Time exposing (Month(..))
import ZScore.Model


all : Test
all =
    describe "Pages.Nutrition.Activity"
        [ measurementOutOfRangeTests
        , notTakenAfterReloadTests
        , nutritionAssessmentRewritesTests
        , olderEncounterAssessmentTests
        ]


{-| What the Save action does with a measurement that is outside the range it
can take.

The measurement is named on a popup and nothing is saved. The form is left as
it is, so the measurement can be entered again.

-}
measurementOutOfRangeTests : Test
measurementOutOfRangeTests =
    let
        modelWith height muac weight =
            { emptyModel
                | heightData = { form = { emptyHeightForm | height = height } }
                , muacData = { form = { emptyMuacForm | muac = muac } }
                , weightData = { form = { emptyWeightForm | weight = weight } }
            }

        preSaveAt site model msg =
            let
                ( updatedModel, _, appMsgs ) =
                    update site (toEntityUuid "encounter") emptyModelIndexedDb msg model
            in
            -- What the popup names, and whether anything was saved.
            ( updatedModel.measurementOutOfRangePopupState, not <| List.isEmpty appMsgs )

        preSave =
            preSaveAt SiteRwanda

        person =
            toEntityUuid "person"
    in
    describe "the save gate"
        [ test "a height outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith (Just 1050) Nothing Nothing)
                    (PreSaveHeight EverySet.empty person Nothing)
                    |> Expect.equal ( [ MeasurementHeight ], False )
        , test "a weight outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith Nothing Nothing (Just 850))
                    (PreSaveWeight EverySet.empty person Nothing)
                    |> Expect.equal ( [ MeasurementWeight ], False )
        , test "a MUAC outside the range names it and saves nothing" <|
            \_ ->
                preSave (modelWith Nothing (Just 125) Nothing)
                    (PreSaveMuac person Nothing)
                    |> Expect.equal ( [ MeasurementMuac ], False )
        , test "a MUAC that is millimetres at Burundi is within range there, and saves" <|
            \_ ->
                preSaveAt SiteBurundi
                    (modelWith Nothing (Just 12.5) Nothing)
                    (PreSaveMuac person Nothing)
                    |> Expect.equal ( [], True )
        , test "a height within the range shows no popup and goes on to save" <|
            \_ ->
                preSave (modelWith (Just 105) Nothing Nothing)
                    (PreSaveHeight EverySet.empty person Nothing)
                    |> Expect.equal ( [], True )
        , test "a weight within the range shows no popup and goes on to save" <|
            \_ ->
                preSave (modelWith Nothing Nothing (Just 12))
                    (PreSaveWeight EverySet.empty person Nothing)
                    |> Expect.equal ( [], True )
        ]


{-| What pressing Save on the CHW Height and Weight forms does to the
encounter.

"After a reload" means the page model is fresh (`emptyModel`): nothing was
typed or ticked in this app run. The encounter's skipped-forms set, which the
view passes in the PreSave message, still says whether the measurement was
recorded as "unable to take". The form on screen is built from that set, so a
height recorded as not taken shows the box ticked and Save enabled.

Save dispatches `PreSaveHeight` / `PreSaveWeight`, which go on to the Save
message when the value is in range, so the tests drive the page through that
message and look at everything it asks the app to do.

-}
notTakenAfterReloadTests : Test
notTakenAfterReloadTests =
    describe "unable to take, Save"
        [ describe "after a reload, with the box still ticked from the encounter"
            [ test "Height saved as unable to take: Save returns to the encounter page with Height still recorded as not taken" <|
                \_ ->
                    runPage SiteRwanda [ heightSave heightSkipped Nothing ]
                        |> expectNotTaken SkippedHeight
            , test "Height saved as unable to take, at Burundi: Save returns to the encounter page with Height still recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi [ heightSave heightSkipped Nothing ]
                        |> expectNotTaken SkippedHeight

            -- Height was once measured, then later recorded as not taken.
            -- Recording "unable to take" leaves the old height measurement in
            -- place, so both reach the page. The skipped set is what the form
            -- shows, so Save must keep Height as not taken and not re-save
            -- the old value.
            , test "Height saved as unable to take over an earlier height value: Save returns to the encounter page with Height still recorded as not taken" <|
                \_ ->
                    runPage SiteRwanda [ heightSave heightSkipped (savedHeight 100) ]
                        |> expectNotTaken SkippedHeight
            , test "Weight saved as unable to take (Burundi): Save returns to the encounter page with Weight still recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi [ weightSave weightSkipped Nothing ]
                        |> expectNotTaken SkippedWeight
            , test "Weight saved as unable to take over an earlier weight value (Burundi): Save returns to the encounter page with Weight still recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi [ weightSave weightSkipped (savedWeight 12) ]
                        |> expectNotTaken SkippedWeight

            -- Both measurements recorded as not taken: each form's Save keeps
            -- its own measurement as not taken.
            , test "Height and Weight both saved as unable to take: Height's Save returns to the encounter page with Height still recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi [ heightSave bothSkipped Nothing ]
                        |> expectNotTaken SkippedHeight
            , test "Height and Weight both saved as unable to take: Weight's Save returns to the encounter page with Weight still recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi [ weightSave bothSkipped Nothing ]
                        |> expectNotTaken SkippedWeight

            -- Only Weight is recorded as not taken. The Height form is not
            -- ticked and has no value, so there is nothing for its Save to
            -- record: Height must not be taken as "not taken" because some
            -- other measurement was.
            , test "only Weight saved as unable to take: an empty Height form saves nothing and stays on the page" <|
                \_ ->
                    runPage SiteBurundi [ heightSave weightSkipped Nothing ]
                        |> Expect.equal []
            ]
        , describe "after a reload, unticking the box and entering a value"
            [ test "Height saved as unable to take, unticked, given a value and saved: stores that value and Height is no longer recorded as not taken" <|
                \_ ->
                    runPage SiteRwanda
                        [ SetHeightNotTaken False
                        , SetHeight "105"
                        , heightSave heightSkipped Nothing
                        ]
                        |> expectValueStored (HeightSaved Nothing (HeightInCm 105)) SkippedHeight
            , test "Height saved as unable to take over an earlier height value, unticked, given a value and saved: stores the new value on that measurement and Height is no longer recorded as not taken" <|
                \_ ->
                    runPage SiteRwanda
                        [ SetHeightNotTaken False
                        , SetHeight "105"
                        , heightSave heightSkipped (savedHeight 100)
                        ]
                        |> expectValueStored (HeightSaved (Just measurementId) (HeightInCm 105)) SkippedHeight
            , test "Weight saved as unable to take (Burundi), unticked, given a value and saved: stores that value and Weight is no longer recorded as not taken" <|
                \_ ->
                    runPage SiteBurundi
                        [ SetWeightNotTaken False
                        , SetWeight "12"
                        , weightSave weightSkipped Nothing
                        ]
                        |> expectValueStored (WeightSaved Nothing (WeightInKg 12)) SkippedWeight
            ]
        , describe "without a reload"
            [ test "Height ticked as unable to take for the first time: Save returns to the encounter page and records Height as not taken" <|
                \_ ->
                    runPage SiteRwanda
                        [ SetHeightNotTaken True
                        , heightSave EverySet.empty Nothing
                        ]
                        |> expectNewlyNotTaken SkippedHeight
            , test "Weight ticked as unable to take for the first time (Burundi): Save returns to the encounter page and records Weight as not taken" <|
                \_ ->
                    runPage SiteBurundi
                        [ SetWeightNotTaken True
                        , weightSave EverySet.empty Nothing
                        ]
                        |> expectNewlyNotTaken SkippedWeight

            -- Already recorded as not taken, and the box unticked and ticked
            -- again in this app run: the workaround the issue describes.
            , test "Height already recorded as not taken, ticked again in this run: Save returns to the encounter page with Height still recorded as not taken" <|
                \_ ->
                    runPage SiteRwanda
                        [ SetHeightNotTaken False
                        , SetHeightNotTaken True
                        , heightSave heightSkipped Nothing
                        ]
                        |> expectNotTaken SkippedHeight
            ]
        , describe "a height saved with a value, after a reload"
            [ test "Height saved with a value, reopened after a reload, edited and saved: stores the new value" <|
                \_ ->
                    runPage SiteRwanda
                        [ SetHeight "105"
                        , heightSave EverySet.empty (savedHeight 100)
                        ]
                        |> expectValueStored (HeightSaved (Just measurementId) (HeightInCm 105)) SkippedHeight
            , test "Height saved with a value, reopened after a reload and saved unchanged: stores the saved value again" <|
                \_ ->
                    runPage SiteRwanda [ heightSave EverySet.empty (savedHeight 100) ]
                        |> expectValueStored (HeightSaved (Just measurementId) (HeightInCm 100)) SkippedHeight
            , test "Weight saved with a value (Burundi), reopened after a reload, edited and saved: stores the new value" <|
                \_ ->
                    runPage SiteBurundi
                        [ SetWeight "13"
                        , weightSave EverySet.empty (savedWeight 12)
                        ]
                        |> expectValueStored (WeightSaved (Just measurementId) (WeightInKg 13)) SkippedWeight
            ]
        ]


{-| What a Save asks the app to do, in terms the criteria use.
-}
type Effect
    = BackToEncounter
    | HeightSaved (Maybe NutritionHeightId) HeightInCm
    | NotTakenAdded SkippedForm
    | NotTakenRemoved SkippedForm
    | OtherEffect
    | WeightSaved (Maybe NutritionWeightId) WeightInKg


toEffect : App.Model.Msg -> Effect
toEffect msg =
    case msg of
        App.Model.MsgIndexedDb (Backend.Model.MsgNutritionEncounter encounterId_ encounterMsg) ->
            if encounterId_ /= encounterId then
                OtherEffect

            else
                case encounterMsg of
                    Backend.NutritionEncounter.Model.AddSkippedForm form ->
                        NotTakenAdded form

                    Backend.NutritionEncounter.Model.RemoveSkippedForm form ->
                        NotTakenRemoved form

                    Backend.NutritionEncounter.Model.SaveHeight _ measurementId_ value ->
                        HeightSaved measurementId_ value

                    Backend.NutritionEncounter.Model.SaveWeight _ measurementId_ value ->
                        WeightSaved measurementId_ value

                    _ ->
                        OtherEffect

        App.Model.SetActivePage (UserPage (NutritionEncounterPage encounterId_)) ->
            if encounterId_ == encounterId then
                BackToEncounter

            else
                OtherEffect

        _ ->
            OtherEffect


{-| Runs the messages, in order, on a page opened fresh after a reload, and
collects everything they asked the app to do.
-}
runPage : Site -> List Msg -> List Effect
runPage site msgs =
    List.foldl
        (\msg ( model, effects ) ->
            let
                ( updatedModel, _, appMsgs ) =
                    update site encounterId emptyModelIndexedDb msg model
            in
            ( updatedModel, effects ++ List.map toEffect appMsgs )
        )
        ( emptyModel, [] )
        msgs
        |> Tuple.second


{-| Back on the encounter page, no value saved, and the measurement not taken
off the skipped set. Adding it to the set again is allowed: it is already
there.
-}
expectNotTaken : SkippedForm -> List Effect -> Expectation
expectNotTaken skippedForm =
    Expect.all
        [ expectBackToEncounter
        , List.filter isValueSaved
            >> Expect.equal []
            >> Expect.onFail "a value was saved"
        , List.member (NotTakenRemoved skippedForm)
            >> Expect.equal False
            >> Expect.onFail "the measurement was taken off the skipped set"
        ]


{-| As `expectNotTaken`, and the measurement is put on the skipped set.
-}
expectNewlyNotTaken : SkippedForm -> List Effect -> Expectation
expectNewlyNotTaken skippedForm =
    Expect.all
        [ expectNotTaken skippedForm
        , List.member (NotTakenAdded skippedForm)
            >> Expect.equal True
            >> Expect.onFail "the measurement was not put on the skipped set"
        ]


{-| Back on the encounter page with exactly this value saved, and the
measurement no longer on the skipped set.
-}
expectValueStored : Effect -> SkippedForm -> List Effect -> Expectation
expectValueStored saved skippedForm =
    Expect.all
        [ expectBackToEncounter
        , List.filter isValueSaved >> Expect.equal [ saved ]
        , List.member (NotTakenAdded skippedForm)
            >> Expect.equal False
            >> Expect.onFail "the measurement was put on the skipped set"
        , List.member (NotTakenRemoved skippedForm)
            >> Expect.equal True
            >> Expect.onFail "the measurement was left on the skipped set"
        ]


expectBackToEncounter : List Effect -> Expectation
expectBackToEncounter =
    List.member BackToEncounter
        >> Expect.equal True
        >> Expect.onFail "Save did not return to the encounter page"


isValueSaved : Effect -> Bool
isValueSaved effect =
    case effect of
        HeightSaved _ _ ->
            True

        WeightSaved _ _ ->
            True

        _ ->
            False


heightSave : EverySet SkippedForm -> Maybe ( NutritionHeightId, NutritionHeight ) -> Msg
heightSave skippedForms saved =
    PreSaveHeight skippedForms childId saved


weightSave : EverySet SkippedForm -> Maybe ( NutritionWeightId, NutritionWeight ) -> Msg
weightSave skippedForms saved =
    PreSaveWeight skippedForms childId saved


savedHeight : Float -> Maybe ( NutritionHeightId, NutritionHeight )
savedHeight value =
    wrapMeasurement measuredOn (HeightInCm value)


savedWeight : Float -> Maybe ( NutritionWeightId, NutritionWeight )
savedWeight value =
    wrapMeasurement measuredOn (WeightInKg value)


heightSkipped : EverySet SkippedForm
heightSkipped =
    EverySet.singleton SkippedHeight


weightSkipped : EverySet SkippedForm
weightSkipped =
    EverySet.singleton SkippedWeight


bothSkipped : EverySet SkippedForm
bothSkipped =
    EverySet.fromList [ SkippedHeight, SkippedWeight ]


{-| The id `wrapMeasurement` gives a saved measurement.
-}
measurementId : EntityUuid a
measurementId =
    toEntityUuid "dummy-id"


encounterId : NutritionEncounterId
encounterId =
    toEntityUuid "encounter"


childId : PersonId
childId =
    toEntityUuid "person"


measuredOn : NominalDate
measuredOn =
    Date.fromCalendarDate 2026 Nov 10


{-| What is saved once a measurement of the Nutrition encounter is saved:
`nutritionAssessmentRewrites` gives the assessment for the warning popup, and
says which stored copies of it to rewrite.

There are two stored copies: the one stored with the nutrition signs, and the
one on the follow-up. The copy stored with the signs is worked out when the
signs are saved, from the measurements saved before them, so it can be stale
("none") once the visit is complete.

The app passes the encounter as it was before the save and as it is after.
The "before" encounter is to go away, so every scenario carries its meaning in
the "after" encounter: what each record stores there. The "before" encounter
is the realistic one, the "after" one less the measurement just saved (or with
its old value, for an edit).

MUAC decides the assessment in these scenarios (normal 13.5, moderate 12,
severe 11), with the signs. Weight never does: there are no growth charts
loaded and no earlier visits, so weight-for-age gives nothing.

-}
nutritionAssessmentRewritesTests : Test
nutritionAssessmentRewritesTests =
    let
        today =
            Date.fromCalendarDate 2026 Nov 20

        -- 12 months old: Height, MUAC, Nutrition signs and Weight are all
        -- mandatory.
        child =
            testChild (Date.add Date.Months -12 today)

        -- 3 months old: MUAC is not expected, so the signs alone decide.
        infant =
            testChild (Date.add Date.Months -3 today)

        measurementsOf visit =
            { emptyNutritionMeasurements
                | height = Maybe.andThen (HeightInCm >> wrapMeasurementWithId "height" today) visit.height
                , muac = Maybe.andThen (MuacInCm >> wrapMeasurementWithId "muac" today) visit.muac
                , nutrition = Maybe.andThen (visitSignsValue >> wrapMeasurementWithId signsRecordId today) visit.signs
                , weight = Maybe.andThen (WeightInKg >> wrapMeasurementWithId "weight" today) visit.weight
                , followUp = Maybe.andThen (visitFollowUpValue >> wrapMeasurementWithId followUpRecordId today) visit.followUp
            }

        assembledFor person skippedForms visit =
            let
                encounter =
                    Backend.NutritionEncounter.Model.emptyNutritionEncounter (toEntityUuid "participant") today NutritionEncounterNurse Nothing

                participant =
                    testParticipant today NutritionEncounter
            in
            { id = encounterId
            , encounter = { encounter | skippedForms = skippedForms }
            , participant = { participant | person = childId }
            , person = person
            , measurements = measurementsOf visit
            , previousMeasurementsWithDates = []
            }

        rewritesWithRequests requests person skippedForms after =
            nutritionAssessmentRewrites today
                ZScore.Model.emptyModel
                EverySet.empty
                False
                { emptyModelIndexedDb
                    | people = Dict.singleton childId (Success person)
                    , nutritionEncounterRequests = Dict.singleton encounterId requests
                }
                (assembledFor person skippedForms after)
                |> rewritesOutcome

        noSaves =
            Backend.NutritionEncounter.Model.emptyModel

        rewritesWith =
            rewritesWithRequests noSaves

        rewrites =
            rewritesWith child EverySet.empty

        -- A severe MUAC and no danger signs, in the order the popup is
        -- compared in (by name).
        severe =
            [ AssesmentDangerSignsNotPresent, AssesmentAcuteMalnutritionSevere ]
    in
    describe "nutritionAssessmentRewrites (individual Nutrition)"
        [ -- The defect as reported. The signs (edema) are saved before
          -- Weight, and stored with "none": the assessment worked out from
          -- Height and MUAC alone. Weight does not change the assessment.
          test "Individual Nutrition: entering Height, MUAC, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | height = Just 75
                            , muac = Just 13.5
                            , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                            , weight = Just 9
                        }
                in
                rewrites after
                    |> Expect.equal
                        (Just
                            { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                            , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                            , followUp = Nothing
                            }
                        )

        -- MUAC is severe before the signs are saved, so the copy stored with
        -- the signs says "no danger signs": the signs were not in yet. The
        -- popup says danger signs are present.
        , test "Individual Nutrition: entering Height, a severe MUAC, Nutrition signs with a danger sign, then Weight, stores the popup's danger signs with the signs" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | height = Just 75
                            , muac = Just 11
                            , signs = Just ( [ Apathy ], severe )
                            , weight = Just 9
                        }
                in
                rewrites after
                    |> Expect.equal
                        (Just
                            { popup = [ AssesmentDangerSignsPresent, AssesmentAcuteMalnutritionSevere ]
                            , nutrition = signsRewritten [ Apathy ] [ "danger-signs-present", "malnutrition-severe" ]
                            , followUp = Nothing
                            }
                        )

        -- Under 6 months MUAC is not taken: Height, signs, then Weight.
        , test "Individual Nutrition, a child under 6 months: entering Height, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | height = Just 60
                            , signs = Just ( [ Apathy, PoorAppetite ], [ NoNutritionAssessment ] )
                            , weight = Just 5
                        }
                in
                rewritesWith infant EverySet.empty after
                    |> Expect.equal
                        (Just
                            { popup = [ AssesmentMalnutritionSigns [ Apathy, PoorAppetite ] ]
                            , nutrition = signsRewritten [ Apathy, PoorAppetite ] [ "malnutrition-signs" ]
                            , followUp = Nothing
                            }
                        )
        , describe "in any activity order"
            [ test "Individual Nutrition: entering MUAC, Nutrition signs, Weight, then Height, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )

            -- Height recorded as "unable to take" (CHW, Burundi) completes
            -- Height as a measured one does.
            , test "Individual Nutrition: Height recorded as unable to take, MUAC, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | muac = Just 13.5
                                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                            }
                    in
                    rewritesWith child (EverySet.singleton SkippedHeight) after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )

            -- MUAC last changes the assessment, from the signs alone to a
            -- severe MUAC.
            , test "Individual Nutrition: entering Height, Nutrition signs, Weight, then MUAC, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 11
                                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentDangerSignsPresent, AssesmentAcuteMalnutritionSevere ]
                                , nutrition = signsRewritten [ Edema ] [ "danger-signs-present", "malnutrition-severe" ]
                                , followUp = Nothing
                                }
                            )

            -- Signs last: stored with the assessment worked out before them,
            -- a severe MUAC with no danger signs.
            , test "Individual Nutrition: entering Height, MUAC, Weight, then Nutrition signs, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 11
                                , signs = Just ( [ Edema ], severe )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentDangerSignsPresent, AssesmentAcuteMalnutritionSevere ]
                                , nutrition = signsRewritten [ Edema ] [ "danger-signs-present", "malnutrition-severe" ]
                                , followUp = Nothing
                                }
                            )
            ]
        , describe "no assessment"
            [ -- MUAC was 12 (moderate) when the signs were saved, then
              -- corrected to 13.5 before Weight. Nothing is rewritten while
              -- a mandatory measurement is missing, so the stale moderate
              -- copy is still there when Weight completes the visit.
              test "Individual Nutrition: when there is no assessment, the copy stored with the signs means \"no assessment\": a stale assessment is replaced" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ NormalChildNutrition ], [ AssesmentAcuteMalnutritionModerate, AssesmentDangerSignsNotPresent ] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = []
                                , nutrition = signsRewritten [ NormalChildNutrition ] [ "none" ]
                                , followUp = Nothing
                                }
                            )
            , test "Individual Nutrition: when there is no assessment, a copy stored with the signs as \"none\" already means \"no assessment\", and nothing is saved" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = Nothing })
            , test "Individual Nutrition: when there is no assessment, an empty copy stored with the signs already means \"no assessment\", and nothing is saved" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ NormalChildNutrition ], [] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = Nothing })
            ]
        , describe "editing a measurement"
            [ -- Both copies store the severe assessment. MUAC is corrected
              -- from 11 to 13.5: no assessment any more.
              test "Individual Nutrition: editing a measurement so the assessment changes still updates both stored copies: to \"no assessment\"" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ NormalChildNutrition ], severe )
                                , weight = Just 9
                                , followUp = Just severe
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = []
                                , nutrition = signsRewritten [ NormalChildNutrition ] [ "none" ]
                                , followUp = followUpRewritten [ "none" ]
                                }
                            )

            -- Both copies store the moderate assessment. MUAC is corrected
            -- from 12 to 11.
            , test "Individual Nutrition: editing a measurement so the assessment changes still updates both stored copies: to another assessment" <|
                \_ ->
                    let
                        moderate =
                            [ AssesmentAcuteMalnutritionModerate, AssesmentDangerSignsNotPresent ]

                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 11
                                , signs = Just ( [ NormalChildNutrition ], moderate )
                                , weight = Just 9
                                , followUp = Just moderate
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = severe
                                , nutrition = signsRewritten [ NormalChildNutrition ] [ "danger-signs-not-present", "malnutrition-severe" ]
                                , followUp = followUpRewritten [ "danger-signs-not-present", "malnutrition-severe" ]
                                }
                            )
            ]
        , describe "stored copies that already match"
            [ -- Weight is corrected; both copies store the severe
              -- assessment, the copy stored with the signs in the other
              -- order.
              test "Individual Nutrition: when the stored copy already matches, nothing is saved again" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 11
                                , signs = Just ( [ NormalChildNutrition ], List.reverse severe )
                                , weight = Just 9.2
                                , followUp = Just severe
                            }
                    in
                    rewrites after
                        |> Expect.equal (Just { popup = severe, nutrition = Nothing, followUp = Nothing })

            -- The follow-up was saved from Next Steps with the right
            -- assessment; the copy stored with the signs is still "none".
            -- Height is corrected. Only the stale copy is saved.
            , test "Individual Nutrition: when the follow-up's copy already matches, only the copy stored with the signs is saved" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 76
                                , muac = Just 13.5
                                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                                , followUp = Just [ AssesmentMalnutritionSigns [ Edema ] ]
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )

            -- The follow-up keeps the malnutrition signs with its assessment,
            -- so a sign added later, under 6 months, must reach it.
            , test "Individual Nutrition, a child under 6 months: when a malnutrition sign is added, the follow-up's copy is rewritten with the new signs" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 60
                                , signs = Just ( [ Apathy, PoorAppetite ], [ AssesmentMalnutritionSigns [ Apathy, PoorAppetite ] ] )
                                , weight = Just 5
                                , followUp = Just [ AssesmentMalnutritionSigns [ Apathy ] ]
                            }
                    in
                    rewritesWith infant EverySet.empty after
                        |> Maybe.map (\outcome -> ( outcome.nutrition, outcome.followUp ))
                        |> Expect.equal (Just ( Nothing, followUpRewritten [ "malnutrition-signs" ] ))

            -- How the records read back from the device. The server keeps
            -- "malnutrition-signs" without the signs, and reading it back
            -- fills in the record's own signs: all of them on the record
            -- stored with the signs (apathy and edema), the assessed ones on
            -- the follow-up (edema). Above 6 months only edema counts, so
            -- the popup says edema. Both copies match as the server keeps
            -- them.
            , test "Individual Nutrition: when the stored copies already match as the server keeps them, nothing is saved again, though the signs read back with them differ" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ Apathy, Edema ], [ AssesmentMalnutritionSigns [ Apathy, Edema ] ] )
                                , weight = Just 9.2
                                , followUp = Just [ AssesmentMalnutritionSigns [ Edema ] ]
                            }
                    in
                    rewrites after
                        |> Expect.equal (Just { popup = [ AssesmentMalnutritionSigns [ Edema ] ], nutrition = Nothing, followUp = Nothing })
            ]
        , describe "a save still on its way"
            [ -- The weight edit has rewritten both copies to "no assessment".
              -- The copy stored with the signs is back on the device; the
              -- follow-up's save is still on its way.
              test "Individual Nutrition: while the follow-up's save is on its way, it is not saved again" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 87
                                , muac = Just 14.5
                                , signs = Just ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )
                                , weight = Just 12.2
                                , followUp = Just severe
                            }
                    in
                    rewritesWithRequests { noSaves | saveFollowUp = Loading } child EverySet.empty after
                        |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = Nothing })

            -- The same, once the follow-up's save is done: a copy still
            -- stale on the device then is saved again.
            , test "Individual Nutrition: once the follow-up's save is done, a follow-up still stale is saved" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 87
                                , muac = Just 14.5
                                , signs = Just ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )
                                , weight = Just 12.2
                                , followUp = Just severe
                            }
                    in
                    rewritesWithRequests { noSaves | saveFollowUp = Success () } child EverySet.empty after
                        |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = followUpRewritten [ "none" ] })

            -- The signs were just saved, and their save is still on its way
            -- when the check runs: their copy is still rewritten.
            , test "Individual Nutrition: while the signs' own save is on its way, the copy stored with them is still rewritten" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | height = Just 75
                                , muac = Just 13.5
                                , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                            }
                    in
                    rewritesWithRequests { noSaves | saveNutrition = Loading } child EverySet.empty after
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )
            ]
        , test "Individual Nutrition: while a mandatory measurement is missing, there is nothing to show or save" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | height = Just 75
                            , signs = Just ( [ Edema ], [ NoNutritionAssessment ] )
                            , weight = Just 9
                        }
                in
                rewrites after
                    |> Expect.equal Nothing
        ]


{-| The assessment of a Nutrition encounter that started on an earlier day,
whose weight is saved again today (June 1 2020). The encounter started on
April 1. Its assessment is made as of April 1: it is compared with the visits
before April 1, never with the May 1 visit that came after it, and the child's
age is the age on April 1.

With `linearWeightForAgeZScores` the z-score is the weight minus 10: 7.5 kg is
moderate underweight, 8.5 kg normal.

-}
olderEncounterAssessmentTests : Test
olderEncounterAssessmentTests =
    let
        today =
            Date.fromCalendarDate 2020 Jun 1

        april1 =
            Date.fromCalendarDate 2020 Apr 1

        editedEncounter =
            "encounter-april-1"

        -- The weight of the April 1 encounter, saved again today.
        editedWeight kilograms =
            let
                weight =
                    childWeight NutritionEncounterWeight editedEncounter april1 kilograms
            in
            { weight | savedOn = today }

        assessEditedEncounter child kilograms otherWeights =
            let
                db =
                    dbWithChildWeights childId child (editedWeight kilograms :: otherWeights)
            in
            generateAssembledData (toEntityUuid editedEncounter) db
                |> RemoteData.toMaybe
                |> Maybe.map (generateNutritionAssessment today linearWeightForAgeZScores db)
    in
    describe "A weight edited on an older Nutrition encounter"
        [ -- A 12-month-old: March 1 was moderate, May 1 normal.
          test "A weight edited on an older Nutrition encounter is compared with the visits before that encounter" <|
            \_ ->
                assessEditedEncounter (testChild (Date.fromCalendarDate 2019 Jun 1))
                    7.5
                    [ childWeight NutritionEncounterWeight "encounter-march-1" (Date.fromCalendarDate 2020 Mar 1) 7.5
                    , childWeight NutritionEncounterWeight "encounter-may-1" (Date.fromCalendarDate 2020 May 1) 8.5
                    ]
                    |> Maybe.map (List.member AssesmentUnderweightModerate)
                    |> Expect.equal (Just True)
        , -- Born November 1 2019: 5 months old on April 1, 7 months old
          -- today. Under 6 months a moderate weight alone is moderate
          -- underweight; from 6 months it needs a moderate earlier visit,
          -- and there is none.
          test "A weight edited on an older Nutrition encounter is assessed with the child's age taken on that encounter's day" <|
            \_ ->
                assessEditedEncounter (testChild (Date.fromCalendarDate 2019 Nov 1))
                    7.5
                    []
                    |> Maybe.map (List.member AssesmentUnderweightModerate)
                    |> Expect.equal (Just True)
        ]

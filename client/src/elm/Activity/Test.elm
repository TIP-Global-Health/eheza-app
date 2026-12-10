module Activity.Test exposing (all)

import Activity.Utils exposing (nutritionAssessmentRewrites)
import AssocList as Dict
import Backend.Clinic.Model exposing (ClinicType(..))
import Backend.Entities exposing (PersonId)
import Backend.Measurement.Model
    exposing
        ( ChildNutritionSign(..)
        , HeightInCm(..)
        , MuacInCm(..)
        , NutritionAssessment(..)
        , WeightInKg(..)
        , emptyChildMeasurements
        )
import Backend.Model exposing (emptyModelIndexedDb)
import Backend.Person.Model exposing (Person)
import Backend.Session.Model exposing (OfflineSession)
import Date
import EverySet
import Expect
import Gizra.NominalDate exposing (NominalDate)
import LocalData exposing (LocalData(..), ReadyStatus(..))
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import TestFixtures
    exposing
        ( NutritionAssessmentVisit
        , emptyNutritionAssessmentVisit
        , followUpRecordId
        , followUpRewritten
        , rewritesOutcome
        , signsRecordId
        , signsRewritten
        , testChild
        , visitFollowUpValue
        , visitSignsValue
        , wrapMeasurementWithId
        )
import Time
import ZScore.Model


all : Test
all =
    describe "Activity"
        [ nutritionAssessmentRewritesTests
        ]


{-| What is saved once a child's measurement is saved in a group session:
`nutritionAssessmentRewrites` gives the assessment for the warning popup, and
says which stored copies of it to rewrite.

There are two stored copies: the one stored with the nutrition signs, and the
one on the follow-up. In a group session the first save of the signs stores
no assessment at all (an empty set).

The app passes the session as it was before the save and as it is after. The
"before" session is to go away, so every scenario carries its meaning in the
"after" session: what each record stores there. The "before" session is the
realistic one, the "after" one less the measurement just saved (or with its
old value, for an edit).

MUAC decides the assessment in these scenarios (normal 13.5, severe 11), with
the signs. Weight never does: there are no growth charts loaded and no earlier
sessions. MUAC, Nutrition signs and Weight are mandatory for a child of 12
months; Height is not.

-}
nutritionAssessmentRewritesTests : Test
nutritionAssessmentRewritesTests =
    let
        today =
            Date.fromCalendarDate 2026 Time.Nov 20

        childId =
            toEntityUuid "child"

        child =
            testChild (Date.add Date.Months -12 today)

        sessionId =
            toEntityUuid "session"

        rewritesWithRequests requests after =
            nutritionAssessmentRewrites today
                ZScore.Model.emptyModel
                EverySet.empty
                False
                sessionId
                childId
                { emptyModelIndexedDb
                    | people = Dict.singleton childId (Success child)
                    , sessionRequests = Dict.singleton sessionId requests
                }
                (sessionWith today childId child after)
                |> rewritesOutcome

        rewrites =
            rewritesWithRequests noSaves

        noSaves =
            Backend.Session.Model.emptyModel

        -- A severe MUAC and no danger signs, in the order the popup is
        -- compared in (by name).
        severe =
            [ AssesmentDangerSignsNotPresent, AssesmentAcuteMalnutritionSevere ]

        edemaFirstSaved =
            { emptyNutritionAssessmentVisit
                | muac = Just 13.5
                , signs = Just ( [ Edema ], [] )
                , weight = Just 9
            }
    in
    describe "nutritionAssessmentRewrites (group session)"
        [ describe "in any activity order"
            [ -- The defect as reported, in a group: the signs (edema) are
              -- saved with no assessment, then Weight completes the child.
              test "Group session: entering MUAC, Nutrition signs, then Weight, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    rewrites edemaFirstSaved
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )

            -- Signs last, with no danger signs: they do not change the
            -- assessment, a severe MUAC.
            , test "Group session: entering MUAC, Weight, then Nutrition signs, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | muac = Just 11
                                , signs = Just ( [ NormalChildNutrition ], [] )
                                , weight = Just 9
                            }
                    in
                    rewrites after
                        |> Expect.equal
                            (Just
                                { popup = severe
                                , nutrition = signsRewritten [ NormalChildNutrition ] [ "danger-signs-not-present", "malnutrition-severe" ]
                                , followUp = Nothing
                                }
                            )

            -- MUAC last changes the assessment, from the signs alone to a
            -- severe MUAC.
            , test "Group session: entering Nutrition signs, Weight, then MUAC, ends with the assessment stored with the signs matching the one in the warning popup" <|
                \_ ->
                    let
                        after =
                            { edemaFirstSaved | muac = Just 11 }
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
        , describe "a save still on its way"
            [ -- The copy stored with the signs is up to date; the follow-up's
              -- new save is still on its way.
              test "Group session: while the follow-up's save is on its way, it is not saved again" <|
                \_ ->
                    let
                        after =
                            { emptyNutritionAssessmentVisit
                                | muac = Just 13.5
                                , signs = Just ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )
                                , weight = Just 9
                                , followUp = Just severe
                            }
                    in
                    rewritesWithRequests { noSaves | saveFollowUpRequest = Dict.singleton childId Loading } after
                        |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = Nothing })
            , test "Group session: while the signs' own save is on its way, the copy stored with them is still rewritten" <|
                \_ ->
                    rewritesWithRequests { noSaves | saveNutritionRequest = Dict.singleton childId Loading } edemaFirstSaved
                        |> Expect.equal
                            (Just
                                { popup = [ AssesmentMalnutritionSigns [ Edema ] ]
                                , nutrition = signsRewritten [ Edema ] [ "malnutrition-signs" ]
                                , followUp = Nothing
                                }
                            )
            ]
        , test "When there is no assessment, the empty copy a group session stores with the signs already means \"no assessment\", and nothing is saved" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | muac = Just 13.5
                            , signs = Just ( [ NormalChildNutrition ], [] )
                            , weight = Just 9
                        }
                in
                rewrites after
                    |> Expect.equal (Just { popup = [], nutrition = Nothing, followUp = Nothing })

        -- Both copies store the severe assessment. MUAC is corrected from
        -- 11 to 13.5: no assessment any more.
        , test "Group session: editing a measurement so the assessment changes still updates both stored copies" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | muac = Just 13.5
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

        -- Weight is corrected; both copies already store the severe
        -- assessment.
        , test "Group session: when the stored copy already matches, nothing is saved again" <|
            \_ ->
                let
                    after =
                        { emptyNutritionAssessmentVisit
                            | muac = Just 11
                            , signs = Just ( [ NormalChildNutrition ], severe )
                            , weight = Just 9.2
                            , followUp = Just severe
                        }
                in
                rewrites after
                    |> Expect.equal (Just { popup = severe, nutrition = Nothing, followUp = Nothing })

        -- The follow-up was saved from Next Steps with the right
        -- assessment; the copy stored with the signs is still empty. Height
        -- is measured afterwards. Only the stale copy is saved.
        , test "Group session: when the follow-up's copy already matches, only the copy stored with the signs is saved" <|
            \_ ->
                let
                    after =
                        { edemaFirstSaved
                            | height = Just 75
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
        , test "Group session: while a mandatory activity is missing, there is nothing to show or save" <|
            \_ ->
                rewrites { edemaFirstSaved | weight = Nothing }
                    |> Expect.equal Nothing
        ]


{-| An open group session held today, where the child is the only one with
measurements, as given by the visit.
-}
sessionWith : NominalDate -> PersonId -> Person -> NutritionAssessmentVisit -> OfflineSession
sessionWith today childId child visit =
    let
        measurements =
            { emptyChildMeasurements
                | height = Maybe.andThen (HeightInCm >> wrapMeasurementWithId "height" today) visit.height
                , muac = Maybe.andThen (MuacInCm >> wrapMeasurementWithId "muac" today) visit.muac
                , nutrition = Maybe.andThen (visitSignsValue >> wrapMeasurementWithId signsRecordId today) visit.signs
                , weight = Maybe.andThen (WeightInKg >> wrapMeasurementWithId "weight" today) visit.weight
                , followUp = Maybe.andThen (visitFollowUpValue >> wrapMeasurementWithId followUpRecordId today) visit.followUp
            }
    in
    { session =
        { startDate = today
        , endDate = Nothing
        , clinicId = toEntityUuid "clinic"
        , clinicType = Pmtct
        , deleted = False
        }
    , allParticipantForms = Dict.empty
    , everyCounselingSchedule = Dict.empty
    , participants = { byId = Dict.empty, byChildId = Dict.empty, byMotherId = Dict.empty }
    , mothers = Dict.empty
    , children = Dict.singleton childId child
    , measurements =
        Ready
            { historical = { mothers = Dict.empty, children = Dict.empty }
            , current = { mothers = Dict.empty, children = Dict.singleton childId measurements }
            , previous = { mothers = Dict.empty, children = Dict.empty }
            }
            NoRecalculate
    }

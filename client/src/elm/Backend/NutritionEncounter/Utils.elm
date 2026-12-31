module Backend.NutritionEncounter.Utils exposing (addEarlierVisits, assessmentRewritesFor, calculateZScoreWeightForAge, generateIndividualChildScoreboardMeasurementsForChild, generateIndividualNutritionMeasurementsForChild, generateIndividualWellChildMeasurementsForChild, generateNutritionAssessment, getAcuteIllnessEncountersForParticipant, getChildScoreboardEncountersForParticipant, getChildScoreboardEncountersForPerson, getHIVEncountersForParticipant, getHomeVisitEncountersForParticipant, getHomeVisitEncountersForPerson, getNCDEncountersForParticipant, getNCDEncountersForPerson, getNewbornExamPregnancySummary, getNutritionEncountersForParticipant, getNutritionEncountersForPerson, getParticipantEncountersByEncounterType, getPrenatalEncountersForParticipant, getTuberculosisEncountersForParticipant, getWellChildEncountersForParticipant, getWellChildEncountersForPerson, nutritionAssessmentForBackend, resolveAllWeightMeasurementsForChild, resolveLatestValue, resolveNCDANeverFilled, resolveNCDANotFilledAfterAgeOfSixMonths, resolvePreviousValuesSetForChild, zScoreWeightForAgeModerate, zScoreWeightForAgeSevere)

import AssocList as Dict exposing (Dict)
import Backend.AcuteIllnessEncounter.Model exposing (AcuteIllnessEncounter)
import Backend.ChildScoreboardEncounter.Model exposing (ChildScoreboardEncounter)
import Backend.Entities exposing (..)
import Backend.HIVEncounter.Model exposing (HIVEncounter)
import Backend.HomeVisitEncounter.Model exposing (HomeVisitEncounter)
import Backend.IndividualEncounterParticipant.Model
import Backend.Measurement.Decoder exposing (decodeNutritionFollowUpValue, decodeNutritionValue)
import Backend.Measurement.Encoder exposing (encodeNutritionFollowUpValueWithType, encodeNutritionValueWithType)
import Backend.Measurement.Model exposing (..)
import Backend.Measurement.Utils
    exposing
        ( getHeightValue
        , getMeasurementValueFunc
        , headCircumferenceTakenValue
        , headCircumferenceValueFunc
        , malnutritionSignsForAssessment
        , mergeEarlierVisits
        , muacIndicationForChild
        , muacValueForSite
        , muacValueFunc
        , weightValueFunc
        )
import Backend.Model exposing (ModelIndexedDb)
import Backend.NCDEncounter.Model exposing (NCDEncounter)
import Backend.NutritionEncounter.Model exposing (NutritionEncounter)
import Backend.Person.Model exposing (Person)
import Backend.Person.Utils exposing (ageInMonths)
import Backend.PrenatalEncounter.Model exposing (PrenatalEncounter)
import Backend.TuberculosisEncounter.Model exposing (TuberculosisEncounter)
import Backend.Utils exposing (everySetsEqual, resolveIndividualParticipantsForPerson)
import Backend.WellChildEncounter.Model exposing (WellChildEncounter)
import Date exposing (Unit(..))
import EverySet exposing (EverySet)
import Gizra.NominalDate exposing (NominalDate)
import Json.Decode
import Json.Encode
import List.Extra
import Maybe.Extra
import Pages.Utils exposing (ifEverySetEmpty)
import RemoteData exposing (RemoteData(..), WebData)
import SyncManager.Model exposing (Site)
import Utils.NominalDate exposing (sortTuplesByDateDesc)
import ZScore.Model exposing (Kilograms(..))
import ZScore.Utils exposing (diffDays, zScoreWeightForAge)


generateNutritionAssessment :
    NominalDate
    -> ZScore.Model.Model
    -> PersonId
    -> Maybe MuacInCm
    -> Maybe (EverySet ChildNutritionSign)
    -> Maybe Float
    -> Bool
    -> ModelIndexedDb
    -> List NutritionAssessment
generateNutritionAssessment currentDate zscores childId muacValue nutritionValue weightValue assessByPreviousWeights db =
    let
        child =
            Dict.get childId db.people
                |> Maybe.andThen RemoteData.toMaybe

        assesmentByMuac =
            muacValue
                |> Maybe.map
                    (\muac ->
                        if muacSevere muac then
                            [ AssesmentAcuteMalnutritionSevere ]

                        else if muacModerate muac then
                            [ AssesmentAcuteMalnutritionModerate ]

                        else
                            []
                    )
                |> Maybe.withDefault []

        assesmentByWeight =
            Maybe.map
                (\child_ ->
                    generateNutritionAssessmentByWeight currentDate zscores childId child_ weightValue assessByPreviousWeights db
                )
                child
                |> Maybe.withDefault []

        assesmentByMuacAndWeight =
            assesmentByMuac ++ assesmentByWeight

        assementByNutritionSigns =
            -- When no oter assement made, we determine it by malnutrition signs.
            if List.isEmpty assesmentByMuacAndWeight then
                Maybe.andThen (ageInMonths currentDate) child
                    |> Maybe.map
                        (\age ->
                            if age < 6 then
                                -- For children under 6 months, we list all danger signs.
                                let
                                    dangerSignsPresent =
                                        not <| List.isEmpty dangerSigns
                                in
                                if dangerSignsPresent then
                                    [ AssesmentMalnutritionSigns dangerSigns ]

                                else
                                    []

                            else if List.member Edema dangerSigns then
                                -- For children above 6 months, we list only Edema.
                                [ AssesmentMalnutritionSigns [ Edema ] ]

                            else
                                []
                        )
                    |> Maybe.withDefault []

            else
            -- When Underweight or Acute Malnutrition, we only state with/without danger signs.
            if
                List.isEmpty dangerSigns
            then
                [ AssesmentDangerSignsNotPresent ]

            else
                [ AssesmentDangerSignsPresent ]

        dangerSigns =
            nutritionValue
                |> Maybe.map
                    (EverySet.toList
                        >> List.filter ((/=) NormalChildNutrition)
                        >> malnutritionSignsForAssessment
                    )
                |> Maybe.withDefault []
    in
    assesmentByMuacAndWeight ++ assementByNutritionSigns


generateNutritionAssessmentByWeight :
    NominalDate
    -> ZScore.Model.Model
    -> PersonId
    -> Person
    -> Maybe Float
    -> Bool
    -> ModelIndexedDb
    -> List NutritionAssessment
generateNutritionAssessmentByWeight currentDate zscores childId child weightValue assessByPreviousWeights db =
    let
        -- One weight per earlier day, newest first, from Nutrition encounters
        -- (dated by encounter) and group sessions. A Nutrition encounter's
        -- weight wins its day. No Well Child weights.
        previousWeights =
            if assessByPreviousWeights then
                let
                    individualWeights =
                        generateIndividualNutritionMeasurementsForChild childId db
                            |> List.filterMap
                                (\( startDate, ( _, measurements ) ) ->
                                    Maybe.map (\( _, weight ) -> ( startDate, weightValueFunc weight.value )) measurements.weight
                                )

                    groupWeights =
                        Dict.get childId db.childMeasurements
                            |> Maybe.andThen RemoteData.toMaybe
                            |> Maybe.map
                                (.weights
                                    >> Dict.values
                                    >> List.map (\measurement -> ( measurement.dateMeasured, weightValueFunc measurement.value ))
                                )
                            |> Maybe.withDefault []
                in
                -- Later entries replace earlier ones of the same day.
                groupWeights
                    ++ individualWeights
                    |> List.filter (\( date, _ ) -> Date.compare date currentDate == LT)
                    |> Dict.fromList
                    |> Dict.toList
                    |> List.sortWith sortTuplesByDateDesc

            else
                -- We do need to assess by previous weights,
                -- so we don't load previous measurements.
                -- All consiquent calculations will produce Nothing.
                []

        assesmentByWeightForAgeZScore =
            calculateZScoreWeightForAge currentDate zscores child weightValue
                |> Maybe.andThen
                    (\zScore ->
                        if zScoreWeightForAgeSevere zScore then
                            Just AssesmentUnderweightSevere

                        else
                            let
                                previousZScore =
                                    List.head previousWeights
                                        |> Maybe.andThen
                                            (\( date, previousWeightValue ) ->
                                                calculateZScoreWeightForAge date zscores child (Just previousWeightValue)
                                            )
                            in
                            if zScoreWeightForAgeModerate currentDate child zScore previousZScore then
                                Just AssesmentUnderweightModerate

                            else
                                Nothing
                    )

        -- 3 consecutive weight losses of minimum 0.5kg per visit
        assesmentByConsecutiveWeight =
            ageInMonths currentDate child
                |> Maybe.andThen
                    (\age ->
                        if age < 6 then
                            Nothing

                        else
                            let
                                fourLatest =
                                    Maybe.map
                                        (\current -> current :: List.map Tuple.second (List.take 3 previousWeights))
                                        weightValue
                                        |> Maybe.withDefault []
                            in
                            if List.length fourLatest < 4 then
                                -- There're less than 4 measuremnts, so we can't determine.
                                Nothing

                            else
                                fourLatest
                                    -- Create a list of diffs between 2 nearstanding values.
                                    |> List.indexedMap
                                        (\index weight ->
                                            List.Extra.getAt (index + 1) fourLatest
                                                |> Maybe.map (\previousWeight -> previousWeight - weight)
                                        )
                                    |> Maybe.Extra.values
                                    |> (\diffs ->
                                            -- Each diff needs to be 0.5 or more
                                            if List.all (\diff -> diff >= 0.5) diffs then
                                                Just AssesmentConsecutiveWeightLoss

                                            else
                                                Nothing
                                       )
                    )
    in
    [ assesmentByWeightForAgeZScore, assesmentByConsecutiveWeight ]
        |> Maybe.Extra.values


generateIndividualNutritionMeasurementsForChild : PersonId -> ModelIndexedDb -> List ( NominalDate, ( NutritionEncounterId, NutritionMeasurements ) )
generateIndividualNutritionMeasurementsForChild childId db =
    Backend.Measurement.Utils.generatePreviousMeasurements getNutritionEncountersForParticipant
        .nutritionMeasurements
        Nothing
        (resolveIndividualParticipantsForPerson childId Backend.IndividualEncounterParticipant.Model.NutritionEncounter db)
        db


generateIndividualWellChildMeasurementsForChild :
    PersonId
    -> ModelIndexedDb
    -> List ( NominalDate, ( WellChildEncounterId, WellChildMeasurements ) )
generateIndividualWellChildMeasurementsForChild childId db =
    Backend.Measurement.Utils.generatePreviousMeasurements getWellChildEncountersForParticipant
        .wellChildMeasurements
        Nothing
        (resolveIndividualParticipantsForPerson childId Backend.IndividualEncounterParticipant.Model.WellChildEncounter db)
        db


generateIndividualChildScoreboardMeasurementsForChild :
    PersonId
    -> ModelIndexedDb
    -> List ( NominalDate, ( ChildScoreboardEncounterId, ChildScoreboardMeasurements ) )
generateIndividualChildScoreboardMeasurementsForChild childId db =
    Backend.Measurement.Utils.generatePreviousMeasurements getChildScoreboardEncountersForParticipant
        .childScoreboardMeasurements
        Nothing
        (resolveIndividualParticipantsForPerson childId Backend.IndividualEncounterParticipant.Model.ChildScoreboardEncounter db)
        db


getNewbornExamPregnancySummary :
    PersonId
    -> ModelIndexedDb
    -> Maybe PregnancySummaryValue
getNewbornExamPregnancySummary childId db =
    generateIndividualWellChildMeasurementsForChild childId db
        |> List.filterMap
            (Tuple.second
                >> Tuple.second
                >> .pregnancySummary
                >> getMeasurementValueFunc
            )
        |> List.head


getAcuteIllnessEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( AcuteIllnessEncounterId, AcuteIllnessEncounter )
getAcuteIllnessEncountersForParticipant =
    getParticipantEncountersByEncounterType .acuteIllnessEncountersByParticipant


getNutritionEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( NutritionEncounterId, NutritionEncounter )
getNutritionEncountersForParticipant =
    getParticipantEncountersByEncounterType .nutritionEncountersByParticipant


getHomeVisitEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( HomeVisitEncounterId, HomeVisitEncounter )
getHomeVisitEncountersForParticipant =
    getParticipantEncountersByEncounterType .homeVisitEncountersByParticipant


getWellChildEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( WellChildEncounterId, WellChildEncounter )
getWellChildEncountersForParticipant =
    getParticipantEncountersByEncounterType .wellChildEncountersByParticipant


getNCDEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( NCDEncounterId, NCDEncounter )
getNCDEncountersForParticipant =
    getParticipantEncountersByEncounterType .ncdEncountersByParticipant


getChildScoreboardEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( ChildScoreboardEncounterId, ChildScoreboardEncounter )
getChildScoreboardEncountersForParticipant =
    getParticipantEncountersByEncounterType .childScoreboardEncountersByParticipant


getTuberculosisEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( TuberculosisEncounterId, TuberculosisEncounter )
getTuberculosisEncountersForParticipant =
    getParticipantEncountersByEncounterType .tuberculosisEncountersByParticipant


getHIVEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( HIVEncounterId, HIVEncounter )
getHIVEncountersForParticipant =
    getParticipantEncountersByEncounterType .hivEncountersByParticipant


getPrenatalEncountersForParticipant : ModelIndexedDb -> IndividualEncounterParticipantId -> List ( PrenatalEncounterId, PrenatalEncounter )
getPrenatalEncountersForParticipant =
    getParticipantEncountersByEncounterType .prenatalEncountersByParticipant


getNutritionEncountersForPerson : ModelIndexedDb -> PersonId -> List ( NutritionEncounterId, NutritionEncounter )
getNutritionEncountersForPerson =
    getPersonEncountersByEncounterType .nutritionEncountersByParticipant Backend.IndividualEncounterParticipant.Model.NutritionEncounter


getHomeVisitEncountersForPerson : ModelIndexedDb -> PersonId -> List ( HomeVisitEncounterId, HomeVisitEncounter )
getHomeVisitEncountersForPerson =
    getPersonEncountersByEncounterType .homeVisitEncountersByParticipant Backend.IndividualEncounterParticipant.Model.HomeVisitEncounter


getWellChildEncountersForPerson : ModelIndexedDb -> PersonId -> List ( WellChildEncounterId, WellChildEncounter )
getWellChildEncountersForPerson =
    getPersonEncountersByEncounterType .wellChildEncountersByParticipant Backend.IndividualEncounterParticipant.Model.WellChildEncounter


getNCDEncountersForPerson : ModelIndexedDb -> PersonId -> List ( NCDEncounterId, NCDEncounter )
getNCDEncountersForPerson =
    getPersonEncountersByEncounterType .ncdEncountersByParticipant Backend.IndividualEncounterParticipant.Model.NCDEncounter


getChildScoreboardEncountersForPerson : ModelIndexedDb -> PersonId -> List ( ChildScoreboardEncounterId, ChildScoreboardEncounter )
getChildScoreboardEncountersForPerson =
    getPersonEncountersByEncounterType .childScoreboardEncountersByParticipant Backend.IndividualEncounterParticipant.Model.ChildScoreboardEncounter


{-| Encounters of every participant of given type that the person has, so
that a duplicate participant's encounters are part of the history.
-}
getPersonEncountersByEncounterType :
    (ModelIndexedDb -> Dict IndividualEncounterParticipantId (WebData (Dict encounterId encounter)))
    -> Backend.IndividualEncounterParticipant.Model.IndividualEncounterType
    -> ModelIndexedDb
    -> PersonId
    -> List ( encounterId, encounter )
getPersonEncountersByEncounterType dataStructureFunc encounterType db personId =
    resolveIndividualParticipantsForPerson personId encounterType db
        |> List.concatMap (getParticipantEncountersByEncounterType dataStructureFunc db)


getParticipantEncountersByEncounterType :
    (ModelIndexedDb -> Dict participantId (WebData (Dict encounterId encounter)))
    -> ModelIndexedDb
    -> participantId
    -> List ( encounterId, encounter )
getParticipantEncountersByEncounterType dataStructureFunc db participantId =
    dataStructureFunc db
        |> Dict.get participantId
        |> Maybe.andThen RemoteData.toMaybe
        |> Maybe.map Dict.toList
        |> Maybe.withDefault []


resolvePreviousMeasurementsSetForChild :
    PersonId
    -> ModelIndexedDb
    -> PreviousMeasurementsSet
resolvePreviousMeasurementsSetForChild childId db =
    let
        individualNutritionMeasurements =
            generateIndividualNutritionMeasurementsForChild childId db

        nutritionHeights =
            resolveIndividualValues individualNutritionMeasurements .height getHeightValue

        nutritionMuacs =
            resolveIndividualValues individualNutritionMeasurements .muac muacValueFunc

        nutritionWeights =
            resolveIndividualValues individualNutritionMeasurements .weight weightValueFunc

        individualWellChildMeasurements =
            generateIndividualWellChildMeasurementsForChild childId db

        wellChildHeights =
            resolveIndividualValues individualWellChildMeasurements .height getHeightValue

        wellChildMuacs =
            resolveIndividualValues individualWellChildMeasurements .muac muacValueFunc

        wellChildWeights =
            resolveIndividualValues individualWellChildMeasurements .weight weightValueFunc

        wellChildHeadCircumferences =
            resolveIndividualValues individualWellChildMeasurements .headCircumference headCircumferenceTakenValue
                |> List.filterMap (\( dateMeasured, cm ) -> Maybe.map (Tuple.pair dateMeasured) cm)

        groupMeasurements =
            Dict.get childId db.childMeasurements
                |> Maybe.andThen RemoteData.toMaybe

        groupHeights =
            groupMeasurements
                |> Maybe.map
                    (.heights
                        >> Dict.values
                        >> List.map (\measurement -> ( measurement.dateMeasured, getHeightValue measurement.value ))
                    )
                |> Maybe.withDefault []

        groupMuacs =
            groupMeasurements
                |> Maybe.map
                    (.muacs
                        >> Dict.values
                        >> List.map (\measurement -> ( measurement.dateMeasured, muacValueFunc measurement.value ))
                    )
                |> Maybe.withDefault []

        groupWeights =
            groupMeasurements
                |> Maybe.map
                    (.weights
                        >> Dict.values
                        >> List.map (\measurement -> ( measurement.dateMeasured, weightValueFunc measurement.value ))
                    )
                |> Maybe.withDefault []
    in
    -- Ordering is applied by `resolveLatestValue` when the most recent value is
    -- selected, so the per-source lists are concatenated here without sorting.
    -- (Previously `headCircumferences` lacked the sort its siblings had, which
    -- made its "previous value" reference show the oldest measurement.)
    { heights = nutritionHeights ++ wellChildHeights ++ groupHeights
    , muacs = nutritionMuacs ++ wellChildMuacs ++ groupMuacs
    , weights = nutritionWeights ++ wellChildWeights ++ groupWeights
    , headCircumferences = wellChildHeadCircumferences
    }
        |> addEarlierVisits
            (List.map (Tuple.second >> Tuple.second) individualWellChildMeasurements
                |> mergeEarlierVisits
            )


{-| Adds the values of the earlier visits after those recorded in E-Heza, so a
value recorded in E-Heza on the same date is the one shown.
-}
addEarlierVisits : List EarlierVisit -> PreviousMeasurementsSet -> PreviousMeasurementsSet
addEarlierVisits visits measurementsSet =
    let
        datedValues valueFunc =
            List.filterMap
                (\visit -> valueFunc visit |> Maybe.map (Tuple.pair visit.date))
                visits
    in
    { measurementsSet
        | heights = measurementsSet.heights ++ datedValues (.height >> Maybe.map getHeightValue)
        , weights = measurementsSet.weights ++ datedValues (.weight >> Maybe.map weightValueFunc)
        , headCircumferences =
            measurementsSet.headCircumferences
                ++ datedValues (.headCircumference >> Maybe.map headCircumferenceValueFunc)
    }


resolveNCDANeverFilled :
    NominalDate
    -> PersonId
    -> ModelIndexedDb
    -> Bool
resolveNCDANeverFilled currentDate childId db =
    resolvePreviousNCDAValuesForChild currentDate childId db
        |> List.isEmpty


resolveNCDANotFilledAfterAgeOfSixMonths :
    NominalDate
    -> PersonId
    -> Person
    -> ModelIndexedDb
    -> Bool
resolveNCDANotFilledAfterAgeOfSixMonths currentDate childId child db =
    Maybe.map
        (\birthDate ->
            resolvePreviousNCDAValuesForChild currentDate childId db
                |> List.filter
                    (\( date, _ ) ->
                        Date.diff Months birthDate date >= 6
                    )
                |> List.isEmpty
        )
        child.birthDate
        |> Maybe.withDefault False


resolvePreviousNCDAValuesForChild :
    NominalDate
    -> PersonId
    -> ModelIndexedDb
    -> List ( NominalDate, NCDAValue )
resolvePreviousNCDAValuesForChild currentDate childId db =
    resolveNCDAValuesForChild childId db
        |> List.filter (\( date, _ ) -> Date.compare date currentDate == LT)


resolveNCDAValuesForChild :
    PersonId
    -> ModelIndexedDb
    -> List ( NominalDate, NCDAValue )
resolveNCDAValuesForChild childId db =
    let
        individualNutritionMeasurements =
            generateIndividualNutritionMeasurementsForChild childId db

        nutritionNCDAs =
            resolveIndividualValues individualNutritionMeasurements .ncda identity

        individualWellChildMeasurements =
            generateIndividualWellChildMeasurementsForChild childId db

        wellChildNCDAs =
            resolveIndividualValues individualWellChildMeasurements .ncda identity

        individualChildScoreboardMeasurements =
            generateIndividualChildScoreboardMeasurementsForChild childId db

        childScoreboardNCDAs =
            resolveIndividualValues individualChildScoreboardMeasurements .ncda identity

        groupMeasurements =
            Dict.get childId db.childMeasurements
                |> Maybe.andThen RemoteData.toMaybe

        groupNCDAs =
            groupMeasurements
                |> Maybe.map
                    (.ncda
                        >> Dict.values
                        >> List.map (\measurement -> ( measurement.dateMeasured, measurement.value ))
                    )
                |> Maybe.withDefault []
    in
    nutritionNCDAs ++ wellChildNCDAs ++ childScoreboardNCDAs ++ groupNCDAs


resolvePreviousValuesSetForChild :
    NominalDate
    -> Site
    -> PersonId
    -> ModelIndexedDb
    -> PreviousValuesSet
resolvePreviousValuesSetForChild currentDate site childId db =
    let
        previousMeasurementsSet =
            resolvePreviousMeasurementsSetForChild childId db
    in
    PreviousValuesSet
        (resolveLatestValue currentDate previousMeasurementsSet.heights)
        (resolveLatestValue currentDate previousMeasurementsSet.muacs
            |> Maybe.map (muacValueForSite site)
        )
        (resolveLatestValue currentDate previousMeasurementsSet.weights)
        (resolveLatestValue currentDate previousMeasurementsSet.headCircumferences)


{-| Select the most recently measured value dated strictly before `currentDate`.

Sorts by measurement date internally, so it does not rely on the input list
being pre-sorted. (A list that was concatenated but not sorted previously caused
the "previous head circumference" reference to show the oldest measurement
instead of the latest.)

-}
resolveLatestValue : NominalDate -> List ( NominalDate, a ) -> Maybe a
resolveLatestValue currentDate =
    List.filter (\( dateMeasured, _ ) -> Date.compare dateMeasured currentDate == LT)
        >> List.sortWith sortTuplesByDateDesc
        >> List.head
        >> Maybe.map Tuple.second


resolveAllWeightMeasurementsForChild : PersonId -> ModelIndexedDb -> List ( NominalDate, Float )
resolveAllWeightMeasurementsForChild childId db =
    let
        nutritionWeights =
            resolveNutritionWeightMeasurementsForChild childId db

        wellChildWeights =
            resolveWellChildWeightMeasurementsForChild childId db
    in
    nutritionWeights
        ++ wellChildWeights
        |> List.sortWith sortTuplesByDateDesc


resolveNutritionWeightMeasurementsForChild : PersonId -> ModelIndexedDb -> List ( NominalDate, Float )
resolveNutritionWeightMeasurementsForChild childId db =
    let
        individualMeasurements =
            generateIndividualNutritionMeasurementsForChild childId db

        individualWeightMeasurements =
            resolveIndividualValues individualMeasurements .weight weightValueFunc

        groupWeightMeasurements =
            Dict.get childId db.childMeasurements
                |> Maybe.withDefault NotAsked
                |> RemoteData.toMaybe
                |> Maybe.map
                    (.weights
                        >> Dict.values
                        >> List.map (\measurement -> ( measurement.dateMeasured, weightValueFunc measurement.value ))
                    )
                |> Maybe.withDefault []
    in
    groupWeightMeasurements
        ++ individualWeightMeasurements
        |> List.sortWith sortTuplesByDateDesc


resolveIndividualValues :
    List ( NominalDate, ( encounterId, measurements ) )
    -> (measurements -> Maybe ( id, Measurement encounter a ))
    -> (a -> b)
    -> List ( NominalDate, b )
resolveIndividualValues measurementsWithDates measurementFunc valueFunc =
    measurementsWithDates
        |> List.filterMap
            (\( _, ( _, measurements ) ) ->
                measurementFunc measurements
                    |> Maybe.map
                        (\measurement ->
                            ( Tuple.second measurement |> .dateMeasured
                            , Tuple.second measurement |> .value |> valueFunc
                            )
                        )
            )
        |> List.reverse


resolveWellChildWeightMeasurementsForChild : PersonId -> ModelIndexedDb -> List ( NominalDate, Float )
resolveWellChildWeightMeasurementsForChild childId db =
    let
        individualMeasurements =
            generateIndividualWellChildMeasurementsForChild childId db
    in
    resolveIndividualValues individualMeasurements .weight weightValueFunc


calculateZScoreWeightForAge : NominalDate -> ZScore.Model.Model -> Person -> Maybe Float -> Maybe Float
calculateZScoreWeightForAge currentDate zscores person =
    Maybe.andThen
        (\weight ->
            Maybe.map
                (\birthDate -> diffDays birthDate currentDate)
                person.birthDate
                |> Maybe.andThen
                    (\ageInDays ->
                        zScoreWeightForAge zscores ageInDays person.gender (Kilograms weight)
                    )
        )


zScoreWeightForAgeModerate : NominalDate -> Person -> Float -> Maybe Float -> Bool
zScoreWeightForAgeModerate currentDate child zScore previousZScore =
    ageInMonths currentDate child
        |> Maybe.map
            (\ageMonths ->
                let
                    isModerate score =
                        score > -3 && score <= -2
                in
                if ageMonths < 6 then
                    -- When child is 0-6 months we examine zScore of curremt encounter.
                    isModerate zScore

                else
                    -- Otherwise, we examine zScore of current and previous encounters.
                    previousZScore
                        |> Maybe.map (\zScorePrevious -> isModerate zScore && isModerate zScorePrevious)
                        |> Maybe.withDefault False
            )
        |> Maybe.withDefault False


zScoreWeightForAgeSevere : Float -> Bool
zScoreWeightForAgeSevere zScore =
    zScore <= -3


muacSevere : MuacInCm -> Bool
muacSevere muac =
    muacIndicationForChild muac == ColorAlertRed


muacModerate : MuacInCm -> Bool
muacModerate muac =
    muacIndicationForChild muac == ColorAlertYellow


{-| The assessment, and each stored copy that reads back differently once
rewritten. Empty counts as "none". A follow-up still being saved is skipped.
-}
assessmentRewritesFor :
    Bool
    -> List NutritionAssessment
    -> Maybe ( nutritionId, { a | value : NutritionValue } )
    -> Maybe ( followUpId, { b | value : NutritionFollowUpValue } )
    -> NutritionAssessmentRewrites nutritionId followUpId
assessmentRewritesFor followUpSaving assessment nutrition followUp =
    let
        assessmentForBackend =
            nutritionAssessmentForBackend assessment

        -- The decoder rebuilds malnutrition signs from the saved signs, so a
        -- copy is compared after the same encoding and decoding.
        rewrite encode decoder =
            Maybe.andThen
                (\( measurementId, measurement ) ->
                    let
                        value =
                            measurement.value

                        rewritten =
                            { value | assesment = assessmentForBackend }

                        readBack =
                            Json.Encode.object (encode "" rewritten)
                                |> Json.Decode.decodeValue decoder
                                |> Result.map .assesment
                                |> Result.withDefault assessmentForBackend
                    in
                    if everySetsEqual (ifEverySetEmpty NoNutritionAssessment value.assesment) readBack then
                        Nothing

                    else
                        Just ( measurementId, rewritten )
                )
    in
    { assessment = assessment
    , nutrition = rewrite encodeNutritionValueWithType decodeNutritionValue nutrition
    , followUp =
        -- The signs' copy is never skipped: the check runs while the signs'
        -- own save is still on its way.
        if followUpSaving then
            Nothing

        else
            rewrite encodeNutritionFollowUpValueWithType decodeNutritionFollowUpValue followUp
    }


nutritionAssessmentForBackend : List NutritionAssessment -> EverySet NutritionAssessment
nutritionAssessmentForBackend assesment =
    EverySet.fromList assesment
        |> ifEverySetEmpty NoNutritionAssessment

module Pages.Report.Utils exposing (altResultNormal, astResultNormal, bilirubinResultNormal, bloodSmearResultNormal, bunResultNormal, compareAcuteIllnessEncounters, compareAcuteIllnessEncountersDesc, creatinineResultNormal, diagnosisEntryStatusToString, earlierVisitsChartData, generateBloodSmearTestResults, getAcuteIllnessDiagnosisForEncounters, getAcuteIllnessEncountersForParticipant, getRandomBloodSugarResultValue, glucoseResultNormal, growthChartsPlotEarlierVisits, hba1cResultNormal, hdlCholesterolResultNormal, hemoglobinResultNormal, hepatitisBResultNormal, hivPCRResultNormal, hivResultNormal, ketoneResultNormal, ldlCholesterolResultNormal, leukocytesResultNormal, malariaRapidTestValues, malariaResultNormal, nitriteResultNormal, partnerHIVResultNormal, phResultNormal, pregnancyResultNormal, proteinResultNormal, randomBloodSugarResultFromValue, randomBloodSugarResultNormal, rhesusResultsNormal, syphilisResultNormal, totalCholesterolResultNormal, triglyceridesResultNormal, urineHaemoglobinValueResultNormal, urobilinogenResultNormal)

import Backend.AcuteIllnessEncounter.Model exposing (AcuteIllnessEncounter)
import Backend.AcuteIllnessEncounter.Types exposing (AcuteIllnessDiagnosis(..))
import Backend.Entities exposing (..)
import Backend.Measurement.Model exposing (..)
import Backend.Measurement.Utils exposing (testPerformedByExecutionNote)
import Backend.Model exposing (ModelIndexedDb)
import Backend.NutritionEncounter.Utils
import Date
import EverySet
import Gizra.NominalDate exposing (NominalDate, diffMonths)
import Maybe.Extra exposing (isJust)
import Measurement.Utils exposing (bloodSmearResultNotSet, bloodSmearResultSet)
import Pages.Report.Model exposing (PaneEntryStatus(..), RandomBloodSugarResult(..), TestReport(..))
import Utils.NominalDate exposing (sortTuplesByDateDesc)
import ZScore.Model exposing (Centimetres(..), Days, Kilograms(..), Length(..), Months(..))
import ZScore.Utils exposing (diffDays)


{-| What the growth charts plot for the earlier visits, given the child's birth
date. A visit gives a point of weight for length only when it has both.
-}
earlierVisitsChartData :
    NominalDate
    -> List EarlierVisit
    ->
        { heightForAge : List ( Days, Months, Centimetres )
        , weightForAge : List ( Days, Months, Kilograms )
        , weightForLengthAndHeight : List ( Length, ZScore.Model.Height, Kilograms )
        , headCircumferenceForAge : List ( Days, Centimetres )
        }
earlierVisitsChartData birthDate visits =
    let
        ageInDays visit =
            diffDays birthDate visit.date

        ageInMonths visit =
            diffMonths birthDate visit.date |> Months
    in
    { heightForAge =
        List.filterMap
            (\visit ->
                Maybe.map (\(HeightInCm cm) -> ( ageInDays visit, ageInMonths visit, Centimetres cm )) visit.height
            )
            visits
    , weightForAge =
        List.filterMap
            (\visit ->
                Maybe.map (\(WeightInKg kg) -> ( ageInDays visit, ageInMonths visit, Kilograms kg )) visit.weight
            )
            visits
    , weightForLengthAndHeight =
        List.filterMap
            (\visit ->
                Maybe.map2
                    (\(HeightInCm cm) (WeightInKg kg) -> ( Length cm, ZScore.Model.Height cm, Kilograms kg ))
                    visit.height
                    visit.weight
            )
            visits
    , headCircumferenceForAge =
        List.filterMap
            (\visit ->
                Maybe.map (\(HeadCircumferenceInCm cm) -> ( ageInDays visit, Centimetres cm )) visit.headCircumference
            )
            visits
    }


{-| Whether any growth chart on the progress report has a point from the earlier
visits. From five years, only the head circumference chart starts at birth.
-}
growthChartsPlotEarlierVisits : Bool -> List EarlierVisit -> Bool
growthChartsPlotEarlierVisits underFiveYears visits =
    if underFiveYears then
        not <| List.isEmpty visits

    else
        List.any (.headCircumference >> isJust) visits


hivResultNormal : TestReport -> Bool
hivResultNormal =
    testReportNormal


hivPCRResultNormal : HIVPCRResult -> Bool
hivPCRResultNormal =
    (==) ResultSuppressedViralLoad


partnerHIVResultNormal : TestResult -> Bool
partnerHIVResultNormal =
    testResultNormal


syphilisResultNormal : TestResult -> Bool
syphilisResultNormal =
    testResultNormal


hepatitisBResultNormal : TestReport -> Bool
hepatitisBResultNormal =
    testReportNormal


malariaResultNormal : TestResult -> Bool
malariaResultNormal =
    testResultNormal


bloodSmearResultNormal : BloodSmearResult -> Bool
bloodSmearResultNormal value =
    bloodSmearResultNotSet value
        || (value == BloodSmearNegative)


{-| Malaria tests that were run as a rapid test. A blood smear is recorded on
the same measurement and carries the same execution note once the lab confirms
the run, so it has to be taken out of the rapid test's history or it appears
there as an entry with no result. A record that carries a smear result is a
smear whatever the ordered flag says, which is how records made before that
flag existed are recognised.
-}
malariaRapidTestValues : List ( NominalDate, MalariaTestValue ) -> List ( NominalDate, MalariaTestValue )
malariaRapidTestValues =
    List.filter
        (\( _, value ) ->
            not (value.bloodSmearOrdered || bloodSmearResultSet value.bloodSmearResult)
        )


{-| Blood smears for the lab results history, most recent first. A smear
belongs there once it has been read, and it is listed under the date it was
taken. A smear is only ever taken when the rapid test was not performed, so
having a result is the whole test.

A smear recorded before that date was written carries none, and there is no
record of when it was taken. Those are listed under the date their measurement
was last saved, which is the day someone read the smear rather than the day it
was taken, and which two smears read on the same day share.

-}
generateBloodSmearTestResults : List ( NominalDate, MalariaTestValue ) -> List ( NominalDate, Maybe BloodSmearResult )
generateBloodSmearTestResults values =
    List.filterMap
        (\( dateMeasured, value ) ->
            if bloodSmearResultSet value.bloodSmearResult then
                Just
                    ( Maybe.withDefault dateMeasured value.executionDate
                    , Just value.bloodSmearResult
                    )

            else
                Nothing
        )
        values
        |> List.sortWith sortTuplesByDateDesc


proteinResultNormal : ProteinValue -> Bool
proteinResultNormal =
    (==) Protein0


phResultNormal : PHValue -> Bool
phResultNormal value =
    not <| List.member value [ Ph40, Ph85 ]


glucoseResultNormal : GlucoseValue -> Bool
glucoseResultNormal =
    (==) Glucose0


leukocytesResultNormal : LeukocytesValue -> Bool
leukocytesResultNormal =
    (==) LeukocytesNegative


nitriteResultNormal : NitriteValue -> Bool
nitriteResultNormal =
    (==) NitriteNegative


urobilinogenResultNormal : UrobilinogenValue -> Bool
urobilinogenResultNormal value =
    List.member value [ Urobilinogen002, Urobilinogen10 ]


urineHaemoglobinValueResultNormal : HaemoglobinValue -> Bool
urineHaemoglobinValueResultNormal =
    (==) HaemoglobinNegative


ketoneResultNormal : KetoneValue -> Bool
ketoneResultNormal =
    (==) KetoneNegative


bilirubinResultNormal : BilirubinValue -> Bool
bilirubinResultNormal =
    (==) BilirubinNegative


randomBloodSugarResultNormal : RandomBloodSugarResult -> Bool
randomBloodSugarResultNormal result =
    case result of
        TestRunBeforeMeal value ->
            value >= 74 && value <= 126

        TestRunAfterMeal value ->
            value >= 74 && value < 200


hemoglobinResultNormal : Float -> Bool
hemoglobinResultNormal value =
    value >= 11 && value <= 16.5


rhesusResultsNormal : Rhesus -> Bool
rhesusResultsNormal =
    (==) RhesusPositive


creatinineResultNormal : Float -> Bool
creatinineResultNormal value =
    value >= 0.5 && value <= 1.3


bunResultNormal : Float -> Bool
bunResultNormal value =
    value >= 6 && value <= 24


altResultNormal : Float -> Bool
altResultNormal value =
    value >= 7 && value <= 56


astResultNormal : Float -> Bool
astResultNormal value =
    value >= 8 && value <= 33


pregnancyResultNormal : TestReport -> Bool
pregnancyResultNormal =
    testReportNormal


hba1cResultNormal : Float -> Bool
hba1cResultNormal value =
    value < 6


totalCholesterolResultNormal : Float -> Bool
totalCholesterolResultNormal value =
    value < 200


ldlCholesterolResultNormal : Float -> Bool
ldlCholesterolResultNormal value =
    value >= 130 && value <= 160


hdlCholesterolResultNormal : Float -> Bool
hdlCholesterolResultNormal value =
    value >= 40 && value <= 60


triglyceridesResultNormal : Float -> Bool
triglyceridesResultNormal value =
    value >= 54 && value <= 150


testReportNormal : TestReport -> Bool
testReportNormal report =
    case report of
        TestPerformed result ->
            testResultNormal result

        TestNotPerformedKnownAsPositive ->
            True


testResultNormal : TestResult -> Bool
testResultNormal =
    (==) TestNegative


getAcuteIllnessEncountersForParticipant :
    ModelIndexedDb
    -> IndividualEncounterParticipantId
    -> List ( AcuteIllnessEncounterId, AcuteIllnessEncounter )
getAcuteIllnessEncountersForParticipant db participantId =
    Backend.NutritionEncounter.Utils.getAcuteIllnessEncountersForParticipant db participantId
        |> List.sortWith (\( _, e1 ) ( _, e2 ) -> compareAcuteIllnessEncountersDesc e1 e2)


getAcuteIllnessDiagnosisForEncounters : List ( AcuteIllnessEncounterId, AcuteIllnessEncounter ) -> Maybe ( NominalDate, AcuteIllnessDiagnosis )
getAcuteIllnessDiagnosisForEncounters encounters =
    List.filterMap
        (\( _, encounter ) ->
            if encounter.diagnosis /= NoAcuteIllnessDiagnosis then
                Just ( encounter.startDate, encounter.diagnosis )

            else
                Nothing
        )
        encounters
        -- We know that encounters are sorted DESC, so the one at
        -- head is the most recent.
        |> List.head


compareAcuteIllnessEncountersDesc :
    { a | startDate : NominalDate, sequenceNumber : Int }
    -> { a | startDate : NominalDate, sequenceNumber : Int }
    -> Order
compareAcuteIllnessEncountersDesc data1 data2 =
    compareAcuteIllnessEncounters data2 data1


compareAcuteIllnessEncounters :
    { a | startDate : NominalDate, sequenceNumber : Int }
    -> { a | startDate : NominalDate, sequenceNumber : Int }
    -> Order
compareAcuteIllnessEncounters data1 data2 =
    case Date.compare data1.startDate data2.startDate of
        LT ->
            LT

        GT ->
            GT

        EQ ->
            compare data1.sequenceNumber data2.sequenceNumber


diagnosisEntryStatusToString : PaneEntryStatus -> String
diagnosisEntryStatusToString status =
    case status of
        StatusOngoing ->
            "ongoing"

        StatusResolved ->
            "resolved"


getRandomBloodSugarResultValue : RandomBloodSugarResult -> Float
getRandomBloodSugarResultValue result =
    case result of
        TestRunBeforeMeal value ->
            value

        TestRunAfterMeal value ->
            value


randomBloodSugarResultFromValue : RandomBloodSugarTestValue encounterId -> Maybe ( NominalDate, Maybe RandomBloodSugarResult )
randomBloodSugarResultFromValue value =
    if testPerformedByExecutionNote value.executionNote then
        Maybe.map2
            (\executionDate testPrerequisites ->
                let
                    result =
                        if EverySet.member PrerequisiteFastFor12h testPrerequisites then
                            Maybe.map TestRunBeforeMeal value.sugarCount

                        else
                            Maybe.map TestRunAfterMeal value.sugarCount
                in
                ( executionDate, result )
            )
            value.executionDate
            value.testPrerequisites

    else
        Nothing

module TestFixtures exposing
    ( ChildWeight
    , NutritionAssessmentVisit
    , RewritesOutcome
    , VisitWithDates
    , WeightPlace(..)
    , afterFiveMinutesOn
    , afterReloadOn
    , childWeight
    , dbWithChildWeights
    , dbWithWellChildVisits
    , earlierVisit
    , earlierVisitsRecord
    , emptyAcuteIllnessMeasurements
    , emptyHIVMeasurements
    , emptyLabsResultsValues
    , emptyNutritionAssessmentVisit
    , emptyNutritionMeasurements
    , emptyTuberculosisMeasurements
    , emptyWellChildMeasurements
    , expectDoseInHistory
    , expectSaveEnabled
    , expectYesAnswerSends
    , finishedVisit
    , followUpRecordId
    , followUpRewritten
    , groupMeasurementsOfVisits
    , labsEntry
    , linearWeightForAgeZScores
    , nurseWith
    , nutritionMeasurementsOfVisit
    , outsideCareMembers
    , rewritesOutcome
    , sameListMembers
    , sameOutsideCare
    , signsRecordId
    , signsRewritten
    , storedAssessment
    , testChild
    , testParticipant
    , testPerson
    , testSyncManagerModel
    , urineGlucoseValue
    , vaccinationQuestionPrevious
    , vaccinationQuestionToday
    , visitFollowUpValue
    , visitSignsValue
    , vitalsValueWith
    , wellChildMeasurementsOfVisit
    , wrapMeasurement
    , wrapMeasurementWithId
    )

{-| Fixtures shared by the unit-test modules (the `*/Test.elm` files).
-}

import AssocList as Dict exposing (Dict)
import Backend.Entities exposing (PersonId, WellChildEarlierVisitsId)
import Backend.Fetch
import Backend.IndividualEncounterParticipant.Model exposing (IndividualEncounterParticipant, IndividualEncounterType(..))
import Backend.Measurement.Model
    exposing
        ( AcuteIllnessMeasurements
        , ChildMeasurementList
        , ChildNutritionSign(..)
        , EarlierVisit
        , FollowUpOption(..)
        , Gender(..)
        , GlucoseValue
        , HIVMeasurements
        , HeadCircumferenceInCm(..)
        , HeightInCm(..)
        , LaboratoryTest
        , LabsResultsValue
        , Measurement
        , MeasurementNote(..)
        , MuacInCm(..)
        , NutritionAssessment(..)
        , NutritionAssessmentRewrites
        , NutritionFollowUpValue
        , NutritionMeasurements
        , NutritionValue
        , OutsideCareValue
        , SkippedForm
        , TestExecutionNote(..)
        , TuberculosisMeasurements
        , UrineDipstickTestValue
        , VitalsValue
        , WeightInKg(..)
        , WellChildEarlierVisits
        , WellChildMeasurements
        , emptyChildMeasurementList
        )
import Backend.Measurement.Utils exposing (nutritionAssessmentToString, nutritionSignToString)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.Nurse.Model exposing (Nurse, Role)
import Backend.NutritionEncounter.Model exposing (NutritionEncounterType(..), emptyNutritionEncounter)
import Backend.Person.Model exposing (Person)
import Backend.WellChildEncounter.Model exposing (WellChildEncounterType(..), emptyWellChildEncounter)
import Date
import EverySet exposing (EverySet)
import Expect exposing (Expectation)
import Gizra.NominalDate exposing (NominalDate, formatDDMMYYYY)
import Html exposing (Html, div)
import Pages.Report.Model exposing (LabsResultsValues)
import RemoteData
import Restful.Endpoint exposing (EntityUuid, fromEntityUuid, toEntityUuid)
import SyncManager.Model exposing (Site(..), SyncInfoStatus(..))
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, containing, tag, text)
import Time
import Utils.AllDict as AllDict
import ZScore.Model exposing (Days(..), Kilograms(..), Months(..))


{-| An adult person. Everything except birthDate/gender is defaulted/empty.
-}
testPerson : Person
testPerson =
    { name = "Test Person"
    , firstName = "Test"
    , secondName = "Person"
    , nationalIdNumber = Nothing
    , hmisNumber = Nothing
    , avatarUrl = Nothing
    , birthDate = Just (Date.fromCalendarDate 1985 Time.Jan 1)
    , isDateOfBirthEstimated = False
    , gender = Female
    , hivStatus = Nothing
    , numberOfChildren = Nothing
    , modeOfDelivery = Nothing
    , ubudehe = Nothing
    , educationLevel = Nothing
    , maritalStatus = Nothing
    , province = Nothing
    , district = Nothing
    , sector = Nothing
    , cell = Nothing
    , village = Nothing
    , registrationLatitude = Nothing
    , registrationLongitude = Nothing
    , saveGPSLocation = False
    , telephoneNumber = Nothing
    , spouseName = Nothing
    , spousePhoneNumber = Nothing
    , nextOfKinName = Nothing
    , nextOfKinPhoneNumber = Nothing
    , healthCenterId = Nothing
    , deleted = False
    , shard = Nothing
    }


{-| `testPerson` named as a child, born on the given date. The birth date is
an argument because every test needs a specific age.
-}
testChild : NominalDate -> Person
testChild birthDate =
    { testPerson | name = "Test Child", secondName = "Child", birthDate = Just birthDate }


{-| An `IndividualEncounterParticipant` of the given encounter type, started
on the given date. Everything else is defaulted/empty.
-}
testParticipant : NominalDate -> IndividualEncounterType -> IndividualEncounterParticipant
testParticipant startDate encounterType =
    { person = toEntityUuid "dummy-person"
    , encounterType = encounterType
    , startDate = startDate
    , endDate = Nothing
    , eddDate = Nothing
    , dateConcluded = Nothing
    , outcome = Nothing
    , deliveryLocation = Nothing
    , newborn = Nothing
    , deleted = False
    , shard = Nothing
    }


{-| A minimal nurse carrying the given health-center and village assignments and
roles; the resilience fields are irrelevant to which location the nurse may use.
-}
nurseWith : List String -> List String -> List Role -> Nurse
nurseWith healthCenterIds villageIds roles =
    { name = "Test Nurse"
    , healthCenters = EverySet.fromList (List.map toEntityUuid healthCenterIds)
    , villages = EverySet.fromList (List.map toEntityUuid villageIds)
    , roles = EverySet.fromList roles
    , email = Nothing
    , pinCode = "1234"
    , resilienceProgramEnabled = False
    , resilienceProgramStartDate = Nothing
    , resilienceRole = Nothing
    , resilienceBirthDate = Nothing
    , resilienceGender = Nothing
    , resilienceEducationLevel = Nothing
    , resilienceUbudehe = Nothing
    , resilienceMaritalStatus = Nothing
    , resilienceNextReminder = Nothing
    , resilienceMessages = Dict.empty
    }


{-| Wrap a measurement `value` into the full `Measurement` record shape that
the per-encounter measurement collections require, paired with a dummy entity
id and the given `dateMeasured`.

The signature is polymorphic in the id tag, encounter type, and value, so it
unifies with each concrete measurements field type.

-}
wrapMeasurement : NominalDate -> value -> Maybe ( EntityUuid id, Measurement encounter value )
wrapMeasurement =
    wrapMeasurementWithId "dummy-id"


{-| `wrapMeasurement` with the entity id given, for tests that must tell two
saved records apart (for example the nutrition signs and the follow-up).
-}
wrapMeasurementWithId : String -> NominalDate -> value -> Maybe ( EntityUuid id, Measurement encounter value )
wrapMeasurementWithId id dateMeasured value =
    Just
        ( toEntityUuid id
        , { dateMeasured = dateMeasured
          , nurse = Nothing
          , healthCenter = Nothing
          , participantId = toEntityUuid "dummy-person"
          , deleted = False
          , encounterId = Nothing
          , value = value
          }
        )


{-| Vitals with the given systolic/diastolic blood pressure. Respiratory rate
is left unset so the prenatal anemia-complication path, which keys off an
elevated respiratory rate, stays inert. Everything else is unset too.
-}
vitalsValueWith : Float -> Float -> VitalsValue
vitalsValueWith sys dia =
    { sys = Just sys
    , dia = Just dia
    , heartRate = Nothing
    , respiratoryRate = Nothing
    , bodyTemperature = Nothing
    , sysRepeated = Nothing
    , diaRepeated = Nothing
    }


{-| A urine dipstick test value with the given glucose reading; all other
fields are defaulted.
-}
urineGlucoseValue : GlucoseValue -> UrineDipstickTestValue
urineGlucoseValue glucose =
    { testVariant = Nothing
    , executionNote = TestNoteRunToday
    , executionDate = Nothing
    , testPrerequisites = Nothing
    , protein = Nothing
    , ph = Nothing
    , glucose = Just glucose
    , leukocytes = Nothing
    , nitrite = Nothing
    , urobilinogen = Nothing
    , haemoglobin = Nothing
    , ketone = Nothing
    , bilirubin = Nothing
    }


{-| The values behind the lab results of a progress report, with no test recorded.
-}
emptyLabsResultsValues : LabsResultsValues encounterId
emptyLabsResultsValues =
    { hiv = []
    , randomBloodSugar = []
    , urineDipstick = []
    , bloodGpRs = []
    , hemoglobin = []
    , hepatitisB = []
    , hivPCR = []
    , partnerHIV = []
    , malaria = []
    , syphilis = []
    , creatinine = []
    , liverFunction = []
    , pregnancy = []
    , hba1c = []
    , lipidPanel = []
    }


emptyNutritionMeasurements : NutritionMeasurements
emptyNutritionMeasurements =
    { muac = Nothing
    , height = Nothing
    , nutrition = Nothing
    , photo = Nothing
    , weight = Nothing
    , sendToHC = Nothing
    , healthEducation = Nothing
    , contributingFactors = Nothing
    , followUp = Nothing
    , ncda = Nothing
    }


{-| The nutrition measurements of one visit, in the same words for Nutrition
(individual), a group session and Well Child. Each program's tests turn it
into that program's measurements.

`signs` holds the nutrition signs together with the assessment stored with
them. `followUp` holds the assessment stored on the follow-up; `Nothing` means
there is no follow-up yet. `headCircumference` is used by Well Child only, and
`height` is not mandatory in a group session.

-}
type alias NutritionAssessmentVisit =
    { height : Maybe Float
    , headCircumference : Maybe Float
    , muac : Maybe Float
    , signs : Maybe ( List ChildNutritionSign, List NutritionAssessment )
    , weight : Maybe Float
    , followUp : Maybe (List NutritionAssessment)
    }


emptyNutritionAssessmentVisit : NutritionAssessmentVisit
emptyNutritionAssessmentVisit =
    { height = Nothing
    , headCircumference = Nothing
    , muac = Nothing
    , signs = Nothing
    , weight = Nothing
    , followUp = Nothing
    }


{-| The id a visit's nutrition signs record is saved under.
-}
signsRecordId : String
signsRecordId =
    "nutrition"


{-| The id a visit's follow-up record is saved under.
-}
followUpRecordId : String
followUpRecordId =
    "follow-up"


{-| The nutrition signs record of a visit: the signs, and the assessment
stored with them.
-}
visitSignsValue : ( List ChildNutritionSign, List NutritionAssessment ) -> NutritionValue
visitSignsValue ( signs, stored ) =
    { signs = EverySet.fromList signs
    , assesment = EverySet.fromList stored
    }


{-| The follow-up record of a visit, follow up in one week, with the given
assessment stored on it.
-}
visitFollowUpValue : List NutritionAssessment -> NutritionFollowUpValue
visitFollowUpValue stored =
    { options = EverySet.singleton OneWeek
    , resolutionDate = Nothing
    , assesment = EverySet.fromList stored
    }


{-| One visit where the dates matter: the day the encounter started, the day
the signs were taken, the day of the weight, MUAC, height and head
circumference, and the day the follow-up was saved.

`id` tells the visits of a child apart: it is the encounter id, or the session
id for a group. `skippedForms` belong to the encounter, and `headCircumference`
to Well Child only.

-}
type alias VisitWithDates =
    { id : String
    , startDate : NominalDate
    , signsDate : NominalDate
    , signs : Maybe ( List ChildNutritionSign, List NutritionAssessment )
    , measuredDate : NominalDate
    , weight : Maybe Float
    , muac : Maybe Float
    , height : Maybe Float
    , headCircumference : Maybe Float
    , followUp : Maybe ( NominalDate, List NutritionAssessment )
    , skippedForms : List SkippedForm
    }


{-| A visit with everything taken on the day it started, that found no
malnutrition and needs no follow-up.
-}
finishedVisit : NominalDate -> VisitWithDates
finishedVisit date =
    { id = Date.toIsoString date
    , startDate = date
    , signsDate = date
    , signs = Just ( [ NormalChildNutrition ], [ NoNutritionAssessment ] )
    , measuredDate = date
    , weight = Just 12
    , muac = Just 14
    , height = Just 86
    , headCircumference = Just 48
    , followUp = Nothing
    , skippedForms = []
    }


{-| A record of the given visit. Its own id is made of the visit's id and the
name of the form, and it points to the visit's encounter.
-}
visitRecord : VisitWithDates -> String -> NominalDate -> value -> ( EntityUuid id, Measurement (EntityUuid encounter) value )
visitRecord visit form date value =
    ( toEntityUuid (visit.id ++ "-" ++ form)
    , { dateMeasured = date
      , nurse = Nothing
      , healthCenter = Nothing
      , participantId = toEntityUuid "child"
      , deleted = False
      , encounterId = Just (toEntityUuid visit.id)
      , value = value
      }
    )


visitSignsRecord : VisitWithDates -> Maybe ( EntityUuid id, Measurement (EntityUuid encounter) NutritionValue )
visitSignsRecord visit =
    Maybe.map (visitSignsValue >> visitRecord visit signsRecordId visit.signsDate) visit.signs


visitFollowUpRecord : VisitWithDates -> Maybe ( EntityUuid id, Measurement (EntityUuid encounter) NutritionFollowUpValue )
visitFollowUpRecord visit =
    Maybe.map
        (\( date, assessment ) -> visitRecord visit followUpRecordId date (visitFollowUpValue assessment))
        visit.followUp


visitMeasuredRecord : VisitWithDates -> String -> (Float -> value) -> Maybe Float -> Maybe ( EntityUuid id, Measurement (EntityUuid encounter) value )
visitMeasuredRecord visit form toValue =
    Maybe.map (toValue >> visitRecord visit form visit.measuredDate)


nutritionMeasurementsOfVisit : VisitWithDates -> NutritionMeasurements
nutritionMeasurementsOfVisit visit =
    { emptyNutritionMeasurements
        | followUp = visitFollowUpRecord visit
        , height = visitMeasuredRecord visit "height" HeightInCm visit.height
        , muac = visitMeasuredRecord visit "muac" MuacInCm visit.muac
        , nutrition = visitSignsRecord visit
        , weight = visitMeasuredRecord visit "weight" WeightInKg visit.weight
    }


wellChildMeasurementsOfVisit : VisitWithDates -> WellChildMeasurements
wellChildMeasurementsOfVisit visit =
    { emptyWellChildMeasurements
        | followUp = visitFollowUpRecord visit
        , headCircumference =
            visitMeasuredRecord visit
                "head-circumference"
                (\value ->
                    { headCircumference = HeadCircumferenceInCm value
                    , notes = EverySet.singleton NoMeasurementNotes
                    }
                )
                visit.headCircumference
        , height = visitMeasuredRecord visit "height" HeightInCm visit.height
        , muac = visitMeasuredRecord visit "muac" MuacInCm visit.muac
        , nutrition = visitSignsRecord visit
        , weight = visitMeasuredRecord visit "weight" WeightInKg visit.weight
    }


{-| A child's group records are kept in one list per form, for all sessions
together.
-}
groupMeasurementsOfVisits : List VisitWithDates -> ChildMeasurementList
groupMeasurementsOfVisits visits =
    let
        ofAllVisits toRecord =
            List.filterMap toRecord visits
                |> Dict.fromList
    in
    { emptyChildMeasurementList
        | followUp = ofAllVisits visitFollowUpRecord
        , heights = ofAllVisits (\visit -> visitMeasuredRecord visit "height" HeightInCm visit.height)
        , muacs = ofAllVisits (\visit -> visitMeasuredRecord visit "muac" MuacInCm visit.muac)
        , nutritions = ofAllVisits visitSignsRecord
        , weights = ofAllVisits (\visit -> visitMeasuredRecord visit "weight" WeightInKg visit.weight)
    }


{-| The expected rewrite of the record stored with the signs: the same
record, the same signs, storing the given assessment (as `storedAssessment`
gives it).
-}
signsRewritten : List ChildNutritionSign -> List String -> Maybe { id : String, signs : List String, assessment : List String }
signsRewritten signs assessment =
    Just
        { id = signsRecordId
        , signs = List.map nutritionSignToString signs |> List.sort
        , assessment = assessment
        }


{-| The expected rewrite of the follow-up: the same record, the same option,
storing the given assessment.
-}
followUpRewritten : List String -> Maybe { id : String, options : List FollowUpOption, assessment : List String }
followUpRewritten assessment =
    Just
        { id = followUpRecordId
        , options = [ OneWeek ]
        , assessment = assessment
        }


{-| An assessment as the server keeps it: the names only, sorted, so
`AssesmentMalnutritionSigns [ Edema ]` is "malnutrition-signs". An empty set
and `NoNutritionAssessment` both read as "none", the stored shape that means
"no assessment".
-}
storedAssessment : EverySet NutritionAssessment -> List String
storedAssessment assessment =
    if EverySet.isEmpty assessment then
        [ nutritionAssessmentToString NoNutritionAssessment ]

    else
        EverySet.toList assessment
            |> List.map nutritionAssessmentToString
            |> List.sort


{-| What `nutritionAssessmentRewrites` returned, in a shape that compares the
same for all three programs: entity ids as strings, assessments as the
server keeps them (`storedAssessment`), signs sorted. The popup keeps the full
assessment, signs included, sorted by name.
-}
type alias RewritesOutcome =
    { popup : List NutritionAssessment
    , nutrition : Maybe { id : String, signs : List String, assessment : List String }
    , followUp : Maybe { id : String, options : List FollowUpOption, assessment : List String }
    }


rewritesOutcome : Maybe (NutritionAssessmentRewrites (EntityUuid a) (EntityUuid b)) -> Maybe RewritesOutcome
rewritesOutcome =
    Maybe.map
        (\rewrites ->
            { popup = List.sortBy nutritionAssessmentToString rewrites.assessment
            , nutrition =
                Maybe.map
                    (\( id, value ) ->
                        { id = fromEntityUuid id
                        , signs = EverySet.toList value.signs |> List.map nutritionSignToString |> List.sort
                        , assessment = storedAssessment value.assesment
                        }
                    )
                    rewrites.nutrition
            , followUp =
                Maybe.map
                    (\( id, value ) ->
                        { id = fromEntityUuid id
                        , options = EverySet.toList value.options
                        , assessment = storedAssessment value.assesment
                        }
                    )
                    rewrites.followUp
            }
        )


emptyAcuteIllnessMeasurements : AcuteIllnessMeasurements
emptyAcuteIllnessMeasurements =
    { symptomsGeneral = Nothing
    , symptomsRespiratory = Nothing
    , symptomsGI = Nothing
    , vitals = Nothing
    , acuteFindings = Nothing
    , malariaTesting = Nothing
    , travelHistory = Nothing
    , exposure = Nothing
    , isolation = Nothing
    , hcContact = Nothing
    , call114 = Nothing
    , treatmentReview = Nothing
    , sendToHC = Nothing
    , medicationDistribution = Nothing
    , muac = Nothing
    , treatmentOngoing = Nothing
    , dangerSigns = Nothing
    , nutrition = Nothing
    , healthEducation = Nothing
    , followUp = Nothing
    , coreExam = Nothing
    , covidTesting = Nothing
    , contactsTracing = Nothing
    }


emptyHIVMeasurements : HIVMeasurements
emptyHIVMeasurements =
    { diagnostics = Nothing
    , followUp = Nothing
    , healthEducation = Nothing
    , medication = Nothing
    , referral = Nothing
    , symptomReview = Nothing
    , treatmentReview = Nothing
    }


emptyTuberculosisMeasurements : TuberculosisMeasurements
emptyTuberculosisMeasurements =
    { diagnostics = Nothing
    , dot = Nothing
    , followUp = Nothing
    , healthEducation = Nothing
    , medication = Nothing
    , referral = Nothing
    , symptomReview = Nothing
    , treatmentReview = Nothing
    }


emptyWellChildMeasurements : WellChildMeasurements
emptyWellChildMeasurements =
    { pregnancySummary = Nothing
    , symptomsReview = Nothing
    , vitals = Nothing
    , height = Nothing
    , muac = Nothing
    , nutrition = Nothing
    , photo = Nothing
    , weight = Nothing
    , contributingFactors = Nothing
    , healthEducation = Nothing
    , followUp = Nothing
    , sendToHC = Nothing
    , headCircumference = Nothing
    , ecd = Nothing
    , albendazole = Nothing
    , mebendezole = Nothing
    , vitaminA = Nothing
    , nextVisit = Nothing
    , bcgImmunisation = Nothing
    , dtpImmunisation = Nothing
    , dtpStandaloneImmunisation = Nothing
    , hpvImmunisation = Nothing
    , ipvImmunisation = Nothing
    , mrImmunisation = Nothing
    , opvImmunisation = Nothing
    , pcv13Immunisation = Nothing
    , rotarixImmunisation = Nothing
    , ncda = Nothing
    , feeding = Nothing
    , hygiene = Nothing
    , foodSecurity = Nothing
    , caring = Nothing
    , earlierVisits = Nothing
    }


{-| A sync manager model with no health centers and nothing synced.
-}
testSyncManagerModel : SyncManager.Model.Model
testSyncManagerModel =
    SyncManager.Model.emptyModel
        { syncInfoGeneral =
            { lastFetchedRevisionId = 0
            , lastSuccesfulContact = 0
            , remainingToUpload = 0
            , remainingToDownload = 0
            , deviceName = ""
            , status = NotAvailable
            , rollbarToken = ""
            , site = SiteUnknown
            , features = EverySet.empty
            }
        , syncInfoAuthorities = Nothing
        , batchSize = 100
        , syncSpeed =
            { idle = 3000
            , cycle = 50
            , offline = 10000
            }
        }


{-| A labs entry with the given performed and completed tests, open for 30
days from the given date.
-}
labsEntry : NominalDate -> List LaboratoryTest -> List LaboratoryTest -> LabsResultsValue
labsEntry date performed completed =
    { performedTests = EverySet.fromList performed
    , completedTests = EverySet.fromList completed
    , resolutionDate = Date.add Date.Days 30 date
    , patientNotified = False
    , reviewState = Nothing
    , testsWithFollowUp = Nothing
    }


{-| Part of the English text of the immunisation form's "administered
previously?" question. Well Child and Prenatal word it alike:
"Did the child / patient receive any <vaccine> immunizations prior to today
that are not recorded above?"
-}
vaccinationQuestionPrevious : String
vaccinationQuestionPrevious =
    "immunizations prior to today"


{-| Part of the English text of the immunisation form's "will receive
today?" question: "Will the child / patient receive the <vaccine>
immunization today?"
-}
vaccinationQuestionToday : String
vaccinationQuestionToday =
    "immunization today"


{-| The immunisation form's dose history holds an entry for the given dose
number (1 for the first dose), dated on the given day.
-}
expectDoseInHistory : Int -> NominalDate -> List (Html msg) -> Expectation
expectDoseInHistory doseNumber date inputs =
    Query.fromHtml (div [] inputs)
        |> Query.find [ class "history" ]
        |> Query.findAll
            [ class "history-entry"
            , containing [ class "dose", text (String.fromInt doseNumber) ]
            , containing [ class "date", text (formatDDMMYYYY date) ]
            ]
        |> Query.count (Expect.equal 1)


{-| The hosts enable Save once every active task of the form is completed.
The triple is what `vaccinationFormDynamicContentAndTasks` returns:
inputs, tasks completed, tasks active.
-}
expectSaveEnabled : ( List (Html msg), Int, Int ) -> Expectation
expectSaveEnabled ( _, completed, active ) =
    Expect.equal active completed


{-| Tapping "Yes" (the first of the two answers) on the n-th yes/no question
of the form (0 for the first) sends the given message. The message carries the dose the question is
about.
-}
expectYesAnswerSends : Int -> msg -> List (Html msg) -> Expectation
expectYesAnswerSends questionIndex msg inputs =
    Query.fromHtml (div [] inputs)
        |> Query.findAll [ class "yes-no" ]
        |> Query.index questionIndex
        |> Query.findAll [ tag "label" ]
        |> Query.first
        |> Event.simulate Event.click
        |> Event.expect msg


{-| The members of one set in a stored Outside Care record. A missing record or
set gives an empty list.
-}
outsideCareMembers : (OutsideCareValue diagnosis -> Maybe (EverySet a)) -> Maybe (OutsideCareValue diagnosis) -> List a
outsideCareMembers get =
    Maybe.andThen get >> Maybe.map EverySet.toList >> Maybe.withDefault []


sameListMembers : List a -> List a -> Bool
sameListMembers xs ys =
    List.all (\x -> List.member x ys) xs && List.all (\y -> List.member y xs) ys


{-| Whether two records hold the same answers, in any order. A missing set
counts as an empty one.
-}
sameOutsideCare : Maybe (OutsideCareValue diagnosis) -> Maybe (OutsideCareValue diagnosis) -> Bool
sameOutsideCare first second =
    let
        same get =
            sameListMembers (outsideCareMembers get first) (outsideCareMembers get second)
    in
    ((first == Nothing) == (second == Nothing))
        && same (.signs >> Just)
        && same .diagnoses
        && same .medications


{-| The device's memory after a page stayed open for more than five minutes.

Each page asks for its data with fetch messages. A message no page has asked
for in five minutes goes to `Backend.Fetch.forget`. So every message of the
pages left earlier that the open page does not ask for itself is forgotten.
On its next rounds the app loads again, from the device, whatever the open
page asks for and memory no longer has.

`store` is everything on the device, and also what memory held before the
five minutes, when every page had been shown.

-}
afterFiveMinutesOn : (ModelIndexedDb -> List MsgIndexedDb) -> List MsgIndexedDb -> ModelIndexedDb -> ModelIndexedDb
afterFiveMinutesOn openPage leftPagesMsgs store =
    let
        stillWanted =
            openPage store
    in
    List.filter (\msg -> not (List.member msg stillWanted)) leftPagesMsgs
        |> List.foldl Backend.Fetch.forget store
        |> loadWantedFrom store openPage fetchRounds


{-| The device's memory after the app reloads on a page: memory starts
empty, and only what that page asks for is loaded, round after round, until
it asks for nothing more.
-}
afterReloadOn : (ModelIndexedDb -> List MsgIndexedDb) -> ModelIndexedDb -> ModelIndexedDb
afterReloadOn openPage store =
    loadWantedFrom store openPage fetchRounds emptyModelIndexedDb


{-| Enough rounds for a page whose messages depend on data the previous
round loaded (an encounter, then its participant, then the person).
-}
fetchRounds : Int
fetchRounds =
    10


loadWantedFrom : ModelIndexedDb -> (ModelIndexedDb -> List MsgIndexedDb) -> Int -> ModelIndexedDb -> ModelIndexedDb
loadWantedFrom store openPage rounds model =
    let
        toLoad =
            openPage model
                |> List.filter (Backend.Fetch.shouldFetch (Time.millisToPosix 0) model)
    in
    if rounds <= 0 || List.isEmpty toLoad then
        model

    else
        List.foldl (loadFrom store) model toLoad
            |> loadWantedFrom store openPage (rounds - 1)


{-| What answering a fetch message puts in memory, taken from the device's
`store`. Each branch writes the same part of memory as the app's handler of
that message. A message not listed here loads nothing.
-}
loadFrom : ModelIndexedDb -> MsgIndexedDb -> ModelIndexedDb -> ModelIndexedDb
loadFrom store msg model =
    case msg of
        FetchAcuteIllnessEncounter id ->
            { model | acuteIllnessEncounters = copyEntries [ id ] store.acuteIllnessEncounters model.acuteIllnessEncounters }

        FetchAcuteIllnessEncounters ids ->
            { model | acuteIllnessEncounters = copyEntries ids store.acuteIllnessEncounters model.acuteIllnessEncounters }

        FetchAcuteIllnessEncountersForParticipant id ->
            { model | acuteIllnessEncountersByParticipant = copyEntries [ id ] store.acuteIllnessEncountersByParticipant model.acuteIllnessEncountersByParticipant }

        FetchAcuteIllnessEncountersForParticipants ids ->
            { model | acuteIllnessEncountersByParticipant = copyEntries ids store.acuteIllnessEncountersByParticipant model.acuteIllnessEncountersByParticipant }

        FetchAcuteIllnessMeasurements id ->
            { model | acuteIllnessMeasurements = copyEntries [ id ] store.acuteIllnessMeasurements model.acuteIllnessMeasurements }

        FetchClinics ->
            { model | clinics = store.clinics }

        FetchFollowUpMeasurements id ->
            { model | followUpMeasurements = copyEntries [ id ] store.followUpMeasurements model.followUpMeasurements }

        FetchFollowUpParticipants ids ->
            { model | people = copyEntries ids store.people model.people }

        FetchHealthCenters ->
            { model | healthCenters = store.healthCenters }

        FetchHIVEncounter id ->
            { model | hivEncounters = copyEntries [ id ] store.hivEncounters model.hivEncounters }

        FetchHIVEncounters ids ->
            { model | hivEncounters = copyEntries ids store.hivEncounters model.hivEncounters }

        FetchHIVEncountersForParticipant id ->
            { model | hivEncountersByParticipant = copyEntries [ id ] store.hivEncountersByParticipant model.hivEncountersByParticipant }

        FetchHIVEncountersForParticipants ids ->
            { model | hivEncountersByParticipant = copyEntries ids store.hivEncountersByParticipant model.hivEncountersByParticipant }

        FetchHomeVisitEncountersForParticipant id ->
            { model | homeVisitEncountersByParticipant = copyEntries [ id ] store.homeVisitEncountersByParticipant model.homeVisitEncountersByParticipant }

        FetchHomeVisitEncountersForParticipants ids ->
            { model | homeVisitEncountersByParticipant = copyEntries ids store.homeVisitEncountersByParticipant model.homeVisitEncountersByParticipant }

        FetchIndividualEncounterParticipant id ->
            { model | individualParticipants = copyEntries [ id ] store.individualParticipants model.individualParticipants }

        FetchIndividualEncounterParticipants ids ->
            { model | individualParticipants = copyEntries ids store.individualParticipants model.individualParticipants }

        FetchIndividualEncounterParticipantsForPeople ids ->
            { model | individualParticipantsByPerson = copyEntries ids store.individualParticipantsByPerson model.individualParticipantsByPerson }

        FetchIndividualEncounterParticipantsForPerson id ->
            { model | individualParticipantsByPerson = copyEntries [ id ] store.individualParticipantsByPerson model.individualParticipantsByPerson }

        FetchPeople ids ->
            { model | people = copyEntries ids store.people model.people }

        FetchPeopleInVillage id ->
            let
                -- The residents' records are stored as people too.
                residents =
                    Dict.get id store.peopleInVillage
                        |> Maybe.andThen RemoteData.toMaybe
                        |> Maybe.map Dict.keys
                        |> Maybe.withDefault []
            in
            { model
                | peopleInVillage = copyEntries [ id ] store.peopleInVillage model.peopleInVillage
                , people = copyEntries residents store.people model.people
            }

        FetchPerson id ->
            { model | people = copyEntries [ id ] store.people model.people }

        FetchPrenatalEncounter id ->
            { model | prenatalEncounters = copyEntries [ id ] store.prenatalEncounters model.prenatalEncounters }

        FetchPrenatalEncounters ids ->
            { model | prenatalEncounters = copyEntries ids store.prenatalEncounters model.prenatalEncounters }

        FetchPrenatalEncountersForParticipant id ->
            { model | prenatalEncountersByParticipant = copyEntries [ id ] store.prenatalEncountersByParticipant model.prenatalEncountersByParticipant }

        FetchPrenatalEncountersForParticipants ids ->
            { model | prenatalEncountersByParticipant = copyEntries ids store.prenatalEncountersByParticipant model.prenatalEncountersByParticipant }

        FetchPrenatalMeasurements id ->
            { model | prenatalMeasurements = copyEntries [ id ] store.prenatalMeasurements model.prenatalMeasurements }

        FetchRelationshipsForPerson id ->
            { model | relationshipsByPerson = copyEntries [ id ] store.relationshipsByPerson model.relationshipsByPerson }

        FetchSession id ->
            { model | sessions = copyEntries [ id ] store.sessions model.sessions }

        FetchSessionsByClinic id ->
            { model | sessionsByClinic = copyEntries [ id ] store.sessionsByClinic model.sessionsByClinic }

        FetchTuberculosisEncounter id ->
            { model | tuberculosisEncounters = copyEntries [ id ] store.tuberculosisEncounters model.tuberculosisEncounters }

        FetchTuberculosisEncounters ids ->
            { model | tuberculosisEncounters = copyEntries ids store.tuberculosisEncounters model.tuberculosisEncounters }

        FetchTuberculosisEncountersForParticipant id ->
            { model | tuberculosisEncountersByParticipant = copyEntries [ id ] store.tuberculosisEncountersByParticipant model.tuberculosisEncountersByParticipant }

        FetchTuberculosisEncountersForParticipants ids ->
            { model | tuberculosisEncountersByParticipant = copyEntries ids store.tuberculosisEncountersByParticipant model.tuberculosisEncountersByParticipant }

        FetchVillages ->
            { model | villages = store.villages }

        FetchWellChildEncounter id ->
            { model | wellChildEncounters = copyEntries [ id ] store.wellChildEncounters model.wellChildEncounters }

        FetchWellChildEncountersForParticipant id ->
            { model | wellChildEncountersByParticipant = copyEntries [ id ] store.wellChildEncountersByParticipant model.wellChildEncountersByParticipant }

        FetchWellChildEncountersForParticipants ids ->
            { model | wellChildEncountersByParticipant = copyEntries ids store.wellChildEncountersByParticipant model.wellChildEncountersByParticipant }

        FetchWellChildMeasurements id ->
            { model | wellChildMeasurements = copyEntries [ id ] store.wellChildMeasurements model.wellChildMeasurements }

        _ ->
            model


{-| Copy the entries of the given keys that `from` has into `into`.
-}
copyEntries : List k -> Dict k v -> Dict k v -> Dict k v
copyEntries keys from into =
    List.foldl
        (\key accum ->
            Dict.get key from
                |> Maybe.map (\value -> Dict.insert key value accum)
                |> Maybe.withDefault accum
        )
        into
        keys


{-| Where one of a child's weights was taken.
-}
type WeightPlace
    = GroupSessionWeight
    | NutritionEncounterWeight
    | WellChildEncounterWeight


{-| One weight in a child's history. `visit` names the encounter, or the
group session, it was taken at, and must be unique. `visitDate` is the day of
that visit (the encounter's start date), and `savedOn` the day the weight was
saved: the same day, unless the weight was edited later.
-}
type alias ChildWeight =
    { place : WeightPlace
    , visit : String
    , visitDate : NominalDate
    , savedOn : NominalDate
    , kilograms : Float
    }


{-| A weight saved on the day of its visit.
-}
childWeight : WeightPlace -> String -> NominalDate -> Float -> ChildWeight
childWeight place visit visitDate kilograms =
    { place = place
    , visit = visit
    , visitDate = visitDate
    , savedOn = visitDate
    , kilograms = kilograms
    }


{-| A `ModelIndexedDb` holding the child, with one Nutrition participant and
one Well Child participant, and every weight in `weights` stored the way the
app stores it: individual weights on their own encounter (named by `visit`),
group weights in the child's group measurements.
-}
dbWithChildWeights : PersonId -> Person -> List ChildWeight -> ModelIndexedDb
dbWithChildWeights childId child weights =
    let
        nutritionParticipantId =
            toEntityUuid "nutrition-participant"

        wellChildParticipantId =
            toEntityUuid "well-child-participant"

        participantStartDate =
            Maybe.withDefault (Date.fromCalendarDate 2000 Time.Jan 1) child.birthDate

        participant encounterType =
            let
                emptyParticipant =
                    testParticipant participantStartDate encounterType
            in
            { emptyParticipant | person = childId }

        participants =
            [ ( nutritionParticipantId, participant NutritionEncounter )
            , ( wellChildParticipantId, participant WellChildEncounter )
            ]

        weightsAt place =
            List.filter (.place >> (==) place) weights

        nutritionWeights =
            weightsAt NutritionEncounterWeight

        wellChildWeights =
            weightsAt WellChildEncounterWeight

        groupWeights =
            weightsAt GroupSessionWeight

        nutritionEncounters =
            List.map
                (\weight ->
                    ( toEntityUuid weight.visit
                    , emptyNutritionEncounter nutritionParticipantId weight.visitDate NutritionEncounterNurse Nothing
                    )
                )
                nutritionWeights

        wellChildEncounters =
            List.map
                (\weight ->
                    ( toEntityUuid weight.visit
                    , emptyWellChildEncounter wellChildParticipantId weight.visitDate PediatricCare Nothing
                    )
                )
                wellChildWeights

        measurementsOf weightsList withWeight =
            weightsList
                |> List.map
                    (\weight ->
                        ( toEntityUuid weight.visit
                        , RemoteData.Success (withWeight (childWeightMeasurement childId weight))
                        )
                    )
                |> Dict.fromList

        successes =
            List.map (Tuple.mapSecond RemoteData.Success) >> Dict.fromList
    in
    { emptyModelIndexedDb
        | people = Dict.singleton childId (RemoteData.Success child)
        , individualParticipantsByPerson = Dict.singleton childId (RemoteData.Success (Dict.fromList participants))
        , individualParticipants = successes participants
        , nutritionEncounters = successes nutritionEncounters
        , nutritionEncountersByParticipant =
            Dict.singleton nutritionParticipantId (RemoteData.Success (Dict.fromList nutritionEncounters))
        , nutritionMeasurements =
            measurementsOf nutritionWeights (\weight -> { emptyNutritionMeasurements | weight = Just weight })
        , wellChildEncounters = successes wellChildEncounters
        , wellChildEncountersByParticipant =
            Dict.singleton wellChildParticipantId (RemoteData.Success (Dict.fromList wellChildEncounters))
        , wellChildMeasurements =
            measurementsOf wellChildWeights (\weight -> { emptyWellChildMeasurements | weight = Just weight })
        , childMeasurements =
            Dict.singleton childId
                (RemoteData.Success
                    { emptyChildMeasurementList
                        | weights =
                            groupWeights
                                |> List.map (childWeightMeasurement childId)
                                |> Dict.fromList
                    }
                )
    }


childWeightMeasurement : PersonId -> ChildWeight -> ( EntityUuid id, Measurement (EntityUuid encounter) WeightInKg )
childWeightMeasurement childId weight =
    ( toEntityUuid ("weight-" ++ weight.visit)
    , { dateMeasured = weight.savedOn
      , nurse = Nothing
      , healthCenter = Nothing
      , participantId = childId
      , deleted = False
      , encounterId = Just (toEntityUuid weight.visit)
      , value = WeightInKg weight.kilograms
      }
    )


{-| Weight-for-age tables in which the z-score is the weight in kg minus 10,
at every age and for both genders: 7.5 kg is moderate underweight (-2.5),
8.5 kg is normal (-1.5) and 6.5 kg is severe underweight (-3.5).
-}
linearWeightForAgeZScores : ZScore.Model.Model
linearWeightForAgeZScores =
    let
        entry =
            { l = 1, m = Kilograms 10, s = 0.1 }

        table =
            { byDay = AllDict.empty (\(Days days) -> days)
            , byMonth =
                List.range 0 240
                    |> List.map (\months -> ( Months months, entry ))
                    |> AllDict.fromList (\(Months months) -> months)
            }

        emptyModel =
            ZScore.Model.emptyModel
    in
    { emptyModel | weightForAge = RemoteData.Success { male = table, female = table } }


{-| A visit made outside E-Heza: its date, then weight in kg, length in cm and
head circumference in cm.
-}
earlierVisit : NominalDate -> Maybe Float -> Maybe Float -> Maybe Float -> EarlierVisit
earlierVisit date weight height headCircumference =
    { date = date
    , weight = Maybe.map WeightInKg weight
    , height = Maybe.map HeightInCm height
    , headCircumference = Maybe.map HeadCircumferenceInCm headCircumference
    }


{-| A child's record of earlier visits, with the given id, saved on the given
date.
-}
earlierVisitsRecord : String -> NominalDate -> List EarlierVisit -> ( WellChildEarlierVisitsId, WellChildEarlierVisits )
earlierVisitsRecord id dateMeasured visits =
    ( toEntityUuid id
    , { dateMeasured = dateMeasured
      , nurse = Nothing
      , healthCenter = Nothing
      , participantId = toEntityUuid "child"
      , deleted = False
      , encounterId = Just (toEntityUuid "well-child-encounter")
      , value = visits
      }
    )


{-| `dbWithChildWeights`, where the child also had the given Well Child visits.
Each one is its name, the day it started and what was measured there. The
weights are those taken elsewhere: Nutrition encounters and group sessions.
-}
dbWithWellChildVisits : PersonId -> Person -> List ( String, NominalDate, WellChildMeasurements ) -> List ChildWeight -> ModelIndexedDb
dbWithWellChildVisits childId child visits weights =
    let
        -- A weight for each visit gives it an encounter. The measurements are
        -- then replaced with those of the visit.
        db =
            weights
                ++ List.map (\( visit, date, _ ) -> childWeight WellChildEncounterWeight visit date 1) visits
                |> dbWithChildWeights childId child
    in
    { db
        | wellChildMeasurements =
            List.map (\( visit, _, measurements ) -> ( toEntityUuid visit, RemoteData.Success measurements )) visits
                |> Dict.fromList
    }

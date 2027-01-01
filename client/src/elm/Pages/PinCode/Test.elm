module Pages.PinCode.Test exposing (all)

import AssocList as Dict
import Backend.Entities exposing (HealthCenterId, VillageId)
import Backend.HealthCenter.Model exposing (HealthCenter)
import Backend.Model exposing (ModelIndexedDb, MsgIndexedDb(..), emptyModelIndexedDb)
import Backend.Nurse.Model exposing (Nurse, Role(..))
import Backend.Person.Model exposing (Initiator(..))
import Backend.Village.Model exposing (Village)
import EverySet
import Expect exposing (Expectation)
import Pages.Page exposing (DashboardPage(..), Page(..), SessionPage(..), UserPage(..))
import Pages.PinCode.Model
import Pages.PinCode.Utils exposing (loginScreenShown)
import Pages.PinCode.View
import RemoteData exposing (RemoteData(..))
import Restful.Endpoint exposing (toEntityUuid)
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import TestFixtures exposing (afterFiveMinutesOn, afterReloadOn, nurseWith)
import Time
import Translate.Model exposing (Language(..))


type alias Selection =
    ( Maybe HealthCenterId, Maybe VillageId )


{-| Works at two of the three health centers.
-}
nurse : Nurse
nurse =
    nurseWith [ "hc1", "hc2" ] [] [ RoleNurse ]


{-| Works in two of the three villages. As on the live sites, the CHW is also
assigned the health center those villages belong to.
-}
chw : Nurse
chw =
    nurseWith [ "hc1" ] [ "v1", "v2" ] [ RoleCHW ]


labTech : Nurse
labTech =
    nurseWith [ "hc1", "hc2" ] [] [ RoleLabTech ]


healthCenter : String -> Maybe HealthCenterId
healthCenter =
    toEntityUuid >> Just


village : String -> Maybe VillageId
village =
    toEntityUuid >> Just


nothingSelected : Selection
nothingSelected =
    ( Nothing, Nothing )


{-| The page for finding a participant, as in the issue.
-}
participantsPage : Page
participantsPage =
    UserPage (PersonsPage Nothing ParticipantDirectoryOrigin)


{-| User pages of different kinds: with and without parameters, and some that
load nothing, or no locations, for themselves.
-}
userPages : List Page
userPages =
    [ UserPage ClinicalPage
    , UserPage ClinicsPage
    , UserPage (DashboardPage PageMain)
    , UserPage GlobalCaseManagementPage
    , UserPage MessagingGuide
    , UserPage MyAccountPage
    , participantsPage
    , UserPage (PersonPage (toEntityUuid "person") ParticipantDirectoryOrigin)
    , UserPage (SessionPage (toEntityUuid "session") AttendancePage)
    , UserPage StockManagementPage
    ]


pagesWithoutLogin : List Page
pagesWithoutLogin =
    [ DevicePage
    , PageNotFound "no-such-page"
    , ServiceWorkerPage
    ]


{-| Expects the same answer on each of the pages.
-}
expectOnEach : List Page -> Bool -> Maybe Nurse -> Selection -> Expectation
expectOnEach pages expected maybeNurse selection =
    List.map (\page -> ( page, loginScreenShown page maybeNurse selection )) pages
        |> Expect.equal (List.map (\page -> ( page, expected )) pages)


{-| Everything the device has stored: three health centers and three villages.
-}
deviceStore : ModelIndexedDb
deviceStore =
    let
        toHealthCenter ( id, name ) =
            ( toEntityUuid id, HealthCenter (toEntityUuid "catchment-area") name False )

        toVillage ( id, name ) =
            ( toEntityUuid id, Village (toEntityUuid "hc1") name "" "" "" "" "" )
    in
    { emptyModelIndexedDb
        | healthCenters =
            [ ( "hc1", "Health Center One" ), ( "hc2", "Health Center Two" ), ( "hc3", "Health Center Three" ) ]
                |> List.map toHealthCenter
                |> Dict.fromList
                |> Success
        , villages =
            [ ( "v1", "Village One" ), ( "v2", "Village Two" ), ( "v3", "Village Three" ) ]
                |> List.map toVillage
                |> Dict.fromList
                |> Success
    }


{-| What the app asks for on the login screen: the lists of locations, for as
long as that screen is what the user sees.
-}
locationsWanted : Page -> Nurse -> Selection -> ModelIndexedDb -> List MsgIndexedDb
locationsWanted page loggedIn selection _ =
    if loginScreenShown page (Just loggedIn) selection then
        locationLists

    else
        []


locationLists : List MsgIndexedDb
locationLists =
    [ FetchHealthCenters, FetchVillages ]


{-| Memory after the app was reloaded, and the user logged in on this page.
-}
reloaded : Page -> Nurse -> Selection -> ModelIndexedDb
reloaded page loggedIn selection =
    afterReloadOn (locationsWanted page loggedIn selection) deviceStore


{-| Memory after more than five minutes on this page. The lists were loaded by
the main page, which was left, so they are forgotten unless still asked for.
-}
fiveMinutesLater : Page -> Nurse -> Selection -> ModelIndexedDb
fiveMinutesLater page loggedIn selection =
    afterFiveMinutesOn (locationsWanted page loggedIn selection) locationLists deviceStore


{-| Expects the choice of a location to have exactly these buttons.
-}
expectButtons : List String -> Page -> Nurse -> Selection -> ModelIndexedDb -> Expectation
expectButtons names page loggedIn selection db =
    let
        screen =
            Pages.PinCode.View.view English
                Time.utc
                (Time.millisToPosix 0)
                EverySet.empty
                page
                (Success ( toEntityUuid "nurse", loggedIn ))
                selection
                Nothing
                Pages.PinCode.Model.emptyModel
                db
                |> Query.fromHtml

        expectCount count selectors =
            Query.findAll (Selector.tag "button" :: Selector.class "primary" :: selectors) screen
                |> Query.count (Expect.equal count)
    in
    Expect.all
        ((\_ -> expectCount (List.length names) [])
            :: List.map (\name _ -> expectCount 1 [ Selector.containing [ Selector.text name ] ]) names
        )
        ()


nurseLocations : List String
nurseLocations =
    [ "Health Center One", "Health Center Two" ]


chwLocations : List String
chwLocations =
    [ "Village One", "Village Two" ]


otherPageLoginTest : Test
otherPageLoginTest =
    describe "login form shown in place of another page"
        [ test "the login form itself is the login screen, on any user page" <|
            \_ -> expectOnEach userPages True Nothing nothingSelected
        , test "the login form is the login screen also when a location is still selected" <|
            -- The location is stored on the device, so it can be there before login.
            \_ -> expectOnEach userPages True Nothing ( healthCenter "hc1", village "v1" )
        , test "a nurse who has not selected a health center is on the login screen" <|
            \_ -> expectOnEach userPages True (Just nurse) nothingSelected
        , test "a CHW who has not selected a village is on the login screen" <|
            \_ -> expectOnEach userPages True (Just chw) nothingSelected
        , test "a CHW with a health center but no village is on the login screen" <|
            \_ -> expectOnEach userPages True (Just chw) ( healthCenter "hc1", Nothing )
        , test "a nurse with a village but no health center is on the login screen" <|
            \_ -> expectOnEach userPages True (Just nurse) ( Nothing, village "v1" )
        , test "a lab technician who has not selected a health center is on the login screen" <|
            \_ -> expectOnEach userPages True (Just labTech) nothingSelected
        , test "a nurse with no health center assigned is on the login screen" <|
            \_ -> expectOnEach userPages True (Just (nurseWith [] [] [ RoleNurse ])) nothingSelected
        ]


buttonsTest : Test
buttonsTest =
    describe "buttons after logging in from a login form shown in place of another page"
        [ test "after a reload, a nurse sees a button for each health center assigned to them" <|
            \_ ->
                reloaded participantsPage nurse nothingSelected
                    |> expectButtons nurseLocations participantsPage nurse nothingSelected
        , test "after a reload, a CHW sees a button for each village assigned to them" <|
            \_ ->
                reloaded participantsPage chw nothingSelected
                    |> expectButtons chwLocations participantsPage chw nothingSelected
        , test "after more than five minutes, a nurse sees a button for each health center assigned to them" <|
            \_ ->
                fiveMinutesLater participantsPage nurse nothingSelected
                    |> expectButtons nurseLocations participantsPage nurse nothingSelected
        , test "after more than five minutes, a CHW sees a button for each village assigned to them" <|
            \_ ->
                fiveMinutesLater participantsPage chw nothingSelected
                    |> expectButtons chwLocations participantsPage chw nothingSelected
        ]


locationSelectedTest : Test
locationSelectedTest =
    describe "after selecting a location, the page the user was on opens"
        [ test "a nurse with an assigned health center selected is past the login screen" <|
            \_ -> expectOnEach userPages False (Just nurse) ( healthCenter "hc2", Nothing )
        , test "a CHW with an assigned village selected is past the login screen" <|
            -- Selecting a village also selects its health center.
            \_ -> expectOnEach userPages False (Just chw) ( healthCenter "hc1", village "v2" )
        , test "a lab technician with an assigned health center selected is past the login screen" <|
            \_ -> expectOnEach userPages False (Just labTech) ( healthCenter "hc1", Nothing )
        , test "a village that is not theirs does not hold back a nurse with an assigned health center" <|
            \_ -> expectOnEach userPages False (Just nurse) ( healthCenter "hc1", village "v3" )
        ]


locationNoLongerAssignedTest : Test
locationNoLongerAssignedTest =
    let
        nurseSelection =
            ( healthCenter "hc3", Nothing )

        -- The health center of the village is still assigned, the village is not.
        chwSelection =
            ( healthCenter "hc1", village "v3" )
    in
    describe "the selected location is no longer assigned to the user"
        [ test "a nurse is on the login screen" <|
            \_ -> expectOnEach userPages True (Just nurse) nurseSelection
        , test "a CHW is on the login screen, though the health center is still assigned" <|
            \_ -> expectOnEach userPages True (Just chw) chwSelection
        , test "a nurse sees the list of assigned health centers with its buttons after a reload" <|
            \_ ->
                reloaded participantsPage nurse nurseSelection
                    |> expectButtons nurseLocations participantsPage nurse nurseSelection
        , test "a CHW sees the list of assigned villages with its buttons after a reload" <|
            \_ ->
                reloaded participantsPage chw chwSelection
                    |> expectButtons chwLocations participantsPage chw chwSelection
        , test "a nurse sees the list of assigned health centers with its buttons after more than five minutes" <|
            \_ ->
                fiveMinutesLater participantsPage nurse nurseSelection
                    |> expectButtons nurseLocations participantsPage nurse nurseSelection
        , test "a CHW sees the list of assigned villages with its buttons after more than five minutes" <|
            \_ ->
                fiveMinutesLater participantsPage chw chwSelection
                    |> expectButtons chwLocations participantsPage chw chwSelection
        ]


mainPageTest : Test
mainPageTest =
    describe "logging in from the main page works as today"
        [ test "the login form is the login screen" <|
            \_ -> expectOnEach [ PinCodePage ] True Nothing nothingSelected
        , test "the choice of a location is the login screen, for a nurse and for a CHW" <|
            \_ ->
                List.map (\user -> loginScreenShown PinCodePage (Just user) nothingSelected) [ nurse, chw ]
                    |> Expect.equal [ True, True ]
        , test "the lists stay loaded once a location is selected, as the main menu shows its name" <|
            \_ ->
                [ loginScreenShown PinCodePage (Just nurse) ( healthCenter "hc1", Nothing )
                , loginScreenShown PinCodePage (Just chw) ( healthCenter "hc1", village "v1" )
                ]
                    |> Expect.equal [ True, True ]
        , test "a nurse sees a button for each health center assigned to them" <|
            \_ ->
                reloaded PinCodePage nurse nothingSelected
                    |> expectButtons nurseLocations PinCodePage nurse nothingSelected
        , test "a CHW sees a button for each village assigned to them" <|
            \_ ->
                reloaded PinCodePage chw nothingSelected
                    |> expectButtons chwLocations PinCodePage chw nothingSelected
        , test "after more than five minutes, a nurse still sees a button for each health center" <|
            \_ ->
                fiveMinutesLater PinCodePage nurse nothingSelected
                    |> expectButtons nurseLocations PinCodePage nurse nothingSelected
        ]


pagesWithoutLoginTest : Test
pagesWithoutLoginTest =
    describe "pages that are not user pages never show the login screen"
        [ test "when nobody is logged in" <|
            \_ -> expectOnEach pagesWithoutLogin False Nothing nothingSelected
        , test "when a nurse has not selected a location" <|
            \_ -> expectOnEach pagesWithoutLogin False (Just nurse) nothingSelected
        , test "when the selected village is no longer assigned to the CHW" <|
            \_ -> expectOnEach pagesWithoutLogin False (Just chw) ( healthCenter "hc1", village "v3" )
        , test "when a nurse has an assigned health center selected" <|
            \_ -> expectOnEach pagesWithoutLogin False (Just nurse) ( healthCenter "hc1", Nothing )
        ]


all : Test
all =
    describe "Pages.PinCode"
        [ otherPageLoginTest
        , buttonsTest
        , locationSelectedTest
        , locationNoLongerAssignedTest
        , mainPageTest
        , pagesWithoutLoginTest
        ]

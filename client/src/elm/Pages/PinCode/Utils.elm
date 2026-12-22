module Pages.PinCode.Utils exposing (loginScreenShown)

import Backend.Entities exposing (HealthCenterId, VillageId)
import Backend.Nurse.Model exposing (Nurse)
import Backend.Nurse.Utils exposing (nurseAuthorizedForLocation)
import Maybe.Extra exposing (isNothing)
import Pages.Page exposing (Page(..))


{-| Whether the login screen is what the user sees: the login form, or the
choice of a location that follows it. It stands in for a user page until the
user is logged in with a location assigned to them.
-}
loginScreenShown : Page -> Maybe Nurse -> ( Maybe HealthCenterId, Maybe VillageId ) -> Bool
loginScreenShown activePage maybeNurse ( healthCenterId, villageId ) =
    case activePage of
        DevicePage ->
            False

        PinCodePage ->
            True

        UserPage _ ->
            isNothing healthCenterId
                || (Maybe.map (nurseAuthorizedForLocation villageId healthCenterId) maybeNurse
                        |> Maybe.withDefault False
                        |> not
                   )

        PageNotFound _ ->
            False

        ServiceWorkerPage ->
            False

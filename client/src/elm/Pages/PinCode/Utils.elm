module Pages.PinCode.Utils exposing (loginScreenShown)

import Backend.Entities exposing (HealthCenterId, VillageId)
import Backend.Nurse.Model exposing (Nurse)
import Pages.Page exposing (Page(..))


{-| Whether the login screen is what the user sees: the login form, or the
choice of a location that follows it.
-}
loginScreenShown : Page -> Maybe Nurse -> ( Maybe HealthCenterId, Maybe VillageId ) -> Bool
loginScreenShown activePage _ _ =
    activePage == PinCodePage

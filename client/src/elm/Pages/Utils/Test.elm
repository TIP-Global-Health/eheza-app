module Pages.Utils.Test exposing (all)

import Backend.Measurement.Utils exposing (muacValueForSite)
import Expect
import Pages.Utils exposing (dropLeadingMinus, muacUnitTransIdForSite, percentageOfTotal, saveButton, setMuacValueForSite)
import SyncManager.Model exposing (Site(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, tag)
import Translate
import Translate.Model exposing (Language(..))


muacValueForSiteTest : Test
muacValueForSiteTest =
    -- MUAC is stored in cm everywhere. Burundi enters and reads it in mm, so the
    -- two conversions have to agree: whatever is typed must come back unchanged.
    describe "MUAC conversions between what is stored and what is shown"
        [ test "Burundi: 220 typed is stored as 22 cm" <|
            \_ ->
                setMuacValueForSite SiteBurundi "220"
                    |> Expect.equal (Just 22)
        , test "Burundi: 22 cm is shown as 220" <|
            \_ ->
                muacValueForSite SiteBurundi 22
                    |> Expect.equal 220
        , test "Burundi: what is typed comes back the same" <|
            \_ ->
                setMuacValueForSite SiteBurundi "225"
                    |> Maybe.map (muacValueForSite SiteBurundi)
                    |> Expect.equal (Just 225)
        , test "Rwanda: the value is left alone in both directions" <|
            \_ ->
                ( setMuacValueForSite SiteRwanda "22.5"
                , muacValueForSite SiteRwanda 22.5
                )
                    |> Expect.equal ( Just 22.5, 22.5 )
        , test "Somalia and unknown sites are left alone too" <|
            \_ ->
                ( muacValueForSite SiteSomalia 22.5
                , muacValueForSite SiteUnknown 22.5
                )
                    |> Expect.equal ( 22.5, 22.5 )
        , test "a value that isn't a number gives nothing" <|
            \_ ->
                setMuacValueForSite SiteBurundi ""
                    |> Expect.equal Nothing
        ]


percentageOfTotalTest : Test
percentageOfTotalTest =
    describe "Pages.Utils.percentageOfTotal"
        [ test "returns 0 when the total is 0, instead of NaN" <|
            \_ ->
                percentageOfTotal 0 0
                    |> Expect.equal 0
        , test "returns 0 for a positive part over a zero total" <|
            \_ ->
                percentageOfTotal 5 0
                    |> Expect.equal 0
        , test "computes a rounded proportion" <|
            \_ ->
                percentageOfTotal 3 4
                    |> Expect.equal 75
        , test "rounds to the nearest whole percent" <|
            \_ ->
                percentageOfTotal 1 3
                    |> Expect.equal 33
        , test "is 100 when part equals total" <|
            \_ ->
                percentageOfTotal 7 7
                    |> Expect.equal 100
        ]


muacUnitTransIdForSiteTest : Test
muacUnitTransIdForSiteTest =
    -- The label has to say the same unit the value is entered and read in, or
    -- the number on screen means something other than what it says.
    describe "muacUnitTransIdForSite"
        [ test "Burundi reads MUAC in millimetres" <|
            \_ ->
                muacUnitTransIdForSite SiteBurundi
                    |> Expect.equal Translate.UnitMillimeter
        , test "everywhere else reads it in centimetres" <|
            \_ ->
                ( muacUnitTransIdForSite SiteRwanda
                , muacUnitTransIdForSite SiteSomalia
                , muacUnitTransIdForSite SiteUnknown
                )
                    |> Expect.equal
                        ( Translate.UnitCentimeter
                        , Translate.UnitCentimeter
                        , Translate.UnitCentimeter
                        )
        ]


dropLeadingMinusTest : Test
dropLeadingMinusTest =
    describe "Pages.Utils.dropLeadingMinus"
        [ test "drops a minus typed in front of a number" <|
            \_ ->
                dropLeadingMinus "-5"
                    |> Expect.equal "5"
        , test "keeps the digits, so the amount typed is not lost" <|
            \_ ->
                dropLeadingMinus "-37.5"
                    |> Expect.equal "37.5"
        , test "leaves a positive number alone" <|
            \_ ->
                dropLeadingMinus "37.5"
                    |> Expect.equal "37.5"
        , test "leaves an empty field alone, so it can still be cleared" <|
            \_ ->
                dropLeadingMinus ""
                    |> Expect.equal ""
        , test "leaves a lone minus as nothing, rather than as a value" <|
            \_ ->
                dropLeadingMinus "-"
                    |> Expect.equal ""
        , test "does not touch a minus that is part of the number, such as an exponent" <|
            -- A number field accepts 1e-5. Removing every minus would turn that
            -- into 1e5, which is a much larger number rather than a smaller one.
            \_ ->
                dropLeadingMinus "1e-5"
                    |> Expect.equal "1e-5"
        , test "drops only the leading minus of a negative exponent value" <|
            \_ ->
                dropLeadingMinus "-1e-5"
                    |> Expect.equal "1e-5"
        ]


type SaveMsg
    = Save


saveButtonTest : Test
saveButtonTest =
    describe "saveButton"
        [ test "a greyed Save sends nothing when activated" <|
            \_ ->
                saveButton English False Save
                    |> Query.fromHtml
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Expect.err
        , test "a greyed Save is shown disabled" <|
            \_ ->
                saveButton English False Save
                    |> Query.fromHtml
                    |> Query.has [ tag "button", class "disabled" ]
        , test "an active Save saves" <|
            \_ ->
                saveButton English True Save
                    |> Query.fromHtml
                    |> Event.simulate Event.click
                    |> Event.expect Save
        ]


all : Test
all =
    describe "Pages.Utils"
        [ percentageOfTotalTest
        , saveButtonTest
        , dropLeadingMinusTest
        , muacValueForSiteTest
        , muacUnitTransIdForSiteTest
        ]

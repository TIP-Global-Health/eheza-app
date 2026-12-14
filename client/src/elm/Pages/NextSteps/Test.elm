module Pages.NextSteps.Test exposing (all)

import Expect
import Html.Events exposing (onClick)
import Pages.NextSteps.View exposing (viewSaveButton)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector exposing (class, tag)
import Translate.Model exposing (Language(..))


type Msg
    = Save


all : Test
all =
    describe "Group session Next Steps Save"
        [ test "a greyed Save sends nothing when activated" <|
            \_ ->
                viewSaveButton English True [ onClick Save ]
                    |> Query.fromHtml
                    |> Query.find [ tag "button" ]
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Expect.err
        , test "a greyed Save is shown disabled" <|
            \_ ->
                viewSaveButton English True [ onClick Save ]
                    |> Query.fromHtml
                    |> Query.find [ tag "button" ]
                    |> Query.has [ class "disabled" ]
        , test "Save saves once every task is answered" <|
            \_ ->
                viewSaveButton English False [ onClick Save ]
                    |> Query.fromHtml
                    |> Query.find [ tag "button" ]
                    |> Event.simulate Event.click
                    |> Event.expect Save
        ]

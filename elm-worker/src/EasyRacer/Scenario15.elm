module EasyRacer.Scenario15 exposing (main)

-- 5 concurrent requests that must all succeed: the first failure cancels the others
-- and ends the group.
--
-- Elm has no fail-fast "all" combinator for concurrent requests (Task.sequence runs
-- them one after another), so the model tracks the open requests by tracker. The
-- first failure cancels the others with Http.cancel, which aborts their requests and
-- closes their connections. Elm gets no notice when a cancellation has finished, so
-- the result request is sent after a short wait, giving the server time to see the
-- closed connections before the result request.

import EasyRacer.Ports as Ports
import Http
import Platform exposing (Program)
import Process
import Random
import Set exposing (Set)
import Task


type alias Flags =
    String


type alias Group =
    { baseUrl : String
    , id : String
    , openTrackers : Set String
    }


type Model
    = AwaitingId String -- baseUrl
    | Running Group
    | Stopping Group
    | Finishing


type Msg
    = NewId Int
    | RequestResponse String (Result Http.Error String)
    | CancellationsDone
    | ResultResponse (Result Http.Error String)


scenarioPath : String
scenarioPath =
    "/15"


init : Flags -> ( Model, Cmd Msg )
init baseUrl =
    ( AwaitingId baseUrl
    , Random.int 0 Random.maxInt |> Random.generate NewId
    )


resultRequest : Group -> Cmd Msg
resultRequest group =
    Http.get
        { url = group.baseUrl ++ scenarioPath ++ "?result=" ++ group.id
        , expect = Http.expectString ResultResponse
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( model, msg ) of
        ( AwaitingId baseUrl, NewId id ) ->
            let
                trackers : List String
                trackers =
                    List.range 1 5 |> List.map String.fromInt

                group : Group
                group =
                    { baseUrl = baseUrl
                    , id = String.fromInt id
                    , openTrackers = Set.fromList trackers
                    }

                request : String -> Cmd Msg
                request tracker =
                    Http.request
                        { method = "GET"
                        , headers = []
                        , url = baseUrl ++ scenarioPath ++ "?" ++ group.id
                        , body = Http.emptyBody
                        , expect = Http.expectString (RequestResponse tracker)
                        , timeout = Nothing
                        , tracker = Just tracker
                        }
            in
            ( Running group
            , trackers |> List.map request |> Cmd.batch
            )

        ( Running group, RequestResponse tracker httpResult ) ->
            let
                remainingTrackers : Set String
                remainingTrackers =
                    group.openTrackers |> Set.remove tracker
            in
            case httpResult of
                Ok _ ->
                    if Set.isEmpty remainingTrackers then
                        -- all succeeded
                        ( Finishing, resultRequest group )

                    else
                        ( Running { group | openTrackers = remainingTrackers }, Cmd.none )

                Err _ ->
                    -- the failure ends the group: cancel the others
                    ( Stopping { group | openTrackers = Set.empty }
                    , Cmd.batch
                        ((remainingTrackers |> Set.toList |> List.map Http.cancel)
                            ++ [ Process.sleep 100 |> Task.perform (\_ -> CancellationsDone) ]
                        )
                    )

        ( Stopping group, CancellationsDone ) ->
            ( Finishing, resultRequest group )

        ( Stopping _, RequestResponse _ _ ) ->
            -- a response from a cancelled request
            ( model, Cmd.none )

        ( Finishing, ResultResponse httpResult ) ->
            ( model
            , httpResult
                |> Result.mapError (\_ -> "result request failed")
                |> Ports.sendResult
            )

        ( Finishing, _ ) ->
            ( model, Cmd.none )

        _ ->
            ( model, Err "Unexpected state" |> Ports.sendResult )


main : Program Flags Model Msg
main =
    Platform.worker
        { init = init
        , update = update
        , subscriptions = always Sub.none
        }

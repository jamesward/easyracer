module EasyRacer.Scenario14 exposing (main)

-- Bounded concurrency with timeouts: one request per item 0 to 99, at most 10 open
-- at a time, each with a 1 second timeout, retrying an item until it gets a 200.
--
-- The model holds the items waiting for a request and the open requests (item to
-- attempt number). Each attempt has its own tracker and a 1 second Process.sleep.
-- When the sleep ends while that attempt is still open, Http.cancel aborts it (which
-- closes its connection) and the item goes back in the queue. A response or timeout
-- for an attempt that's no longer open (it already timed out or completed) is ignored.
-- Whenever a request stops, the next queued items are started, up to 10 open. When
-- every item has a 200 response, the result request is made.

import Dict exposing (Dict)
import EasyRacer.Ports as Ports
import Http
import Platform exposing (Program)
import Process
import Random
import Task


type alias Flags =
    String


type alias Requests =
    { baseUrl : String
    , id : String
    , queued : List Int
    , open : Dict Int Int -- item -> attempt
    , nextAttempt : Int
    , succeeded : Int
    }


type Model
    = AwaitingId String -- baseUrl
    | Requesting Requests
    | Finishing


type Msg
    = NewId Int
    | ItemResponse Int Int (Result Http.Error String)
    | AttemptTimedOut Int Int
    | ResultResponse (Result Http.Error String)


scenarioPath : String
scenarioPath =
    "/14"


itemCount : Int
itemCount =
    100


maxOpen : Int
maxOpen =
    10


timeoutMillis : Float
timeoutMillis =
    1000


init : Flags -> ( Model, Cmd Msg )
init baseUrl =
    ( AwaitingId baseUrl
    , Random.int 0 Random.maxInt |> Random.generate NewId
    )


attemptTracker : Int -> String
attemptTracker attempt =
    "attempt-" ++ String.fromInt attempt


{-| Starts queued items while fewer than 10 requests are open.
-}
startQueued : Requests -> ( Requests, List (Cmd Msg) )
startQueued requests =
    case requests.queued of
        item :: rest ->
            if Dict.size requests.open < maxOpen then
                let
                    attempt : Int
                    attempt =
                        requests.nextAttempt

                    ( startedRequests, cmds ) =
                        startQueued
                            { requests
                                | queued = rest
                                , open = Dict.insert item attempt requests.open
                                , nextAttempt = attempt + 1
                            }
                in
                ( startedRequests
                , Http.request
                    { method = "GET"
                    , headers = []
                    , url = requests.baseUrl ++ scenarioPath ++ "?" ++ requests.id ++ "=" ++ String.fromInt item
                    , body = Http.emptyBody
                    , expect = Http.expectString (ItemResponse item attempt)
                    , timeout = Nothing
                    , tracker = Just (attemptTracker attempt)
                    }
                    :: (Process.sleep timeoutMillis |> Task.perform (\_ -> AttemptTimedOut item attempt))
                    :: cmds
                )

            else
                ( requests, [] )

        [] ->
            ( requests, [] )


{-| After a request stopped: starts the next queued items, or makes the result
request once every item has succeeded.
-}
continue : List (Cmd Msg) -> Requests -> ( Model, Cmd Msg )
continue stopCmds requests =
    if requests.succeeded == itemCount then
        ( Finishing
        , Cmd.batch
            (stopCmds
                ++ [ Http.get
                        { url = requests.baseUrl ++ scenarioPath ++ "?result=" ++ requests.id
                        , expect = Http.expectString ResultResponse
                        }
                   ]
            )
        )

    else
        let
            ( startedRequests, startCmds ) =
                startQueued requests
        in
        -- stopCmds (a cancellation) go before the requests that replace them
        ( Requesting startedRequests, Cmd.batch (stopCmds ++ startCmds) )


isOpen : Int -> Int -> Requests -> Bool
isOpen item attempt requests =
    Dict.get item requests.open == Just attempt


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( model, msg ) of
        ( AwaitingId baseUrl, NewId id ) ->
            continue []
                { baseUrl = baseUrl
                , id = String.fromInt id
                , queued = List.range 0 (itemCount - 1)
                , open = Dict.empty
                , nextAttempt = 0
                , succeeded = 0
                }

        ( Requesting requests, ItemResponse item attempt httpResult ) ->
            if not (isOpen item attempt requests) then
                -- this attempt already timed out
                ( model, Cmd.none )

            else
                let
                    closedRequests : Requests
                    closedRequests =
                        { requests | open = Dict.remove item requests.open }
                in
                case httpResult of
                    Ok _ ->
                        continue [] { closedRequests | succeeded = closedRequests.succeeded + 1 }

                    Err _ ->
                        -- request the item again
                        continue [] { closedRequests | queued = closedRequests.queued ++ [ item ] }

        ( Requesting requests, AttemptTimedOut item attempt ) ->
            if not (isOpen item attempt requests) then
                -- this attempt already completed
                ( model, Cmd.none )

            else
                -- cancel the request, closing its connection, and request the item again
                continue [ Http.cancel (attemptTracker attempt) ]
                    { requests
                        | open = Dict.remove item requests.open
                        , queued = requests.queued ++ [ item ]
                    }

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

module EasyRacer.Scenario13 exposing (main)

-- Bounded concurrency: 200 requests, at most 10 open at a time.
--
-- Elm has no semaphore or bounded-parallelism operator, so the model counts the
-- open requests and the ones not yet started: 10 are started at first, and each
-- response starts the next one, until all have completed. Then the result request
-- is made.

import EasyRacer.Ports as Ports
import Http
import Platform exposing (Program)
import Random


type alias Flags =
    String


type alias Requests =
    { baseUrl : String
    , id : String
    , notStarted : Int
    , open : Int
    }


type Model
    = AwaitingId String -- baseUrl
    | Requesting Requests
    | Finishing


type Msg
    = NewId Int
    | RequestResponse (Result Http.Error String)
    | ResultResponse (Result Http.Error String)


scenarioPath : String
scenarioPath =
    "/13"


totalRequests : Int
totalRequests =
    200


maxOpen : Int
maxOpen =
    10


init : Flags -> ( Model, Cmd Msg )
init baseUrl =
    ( AwaitingId baseUrl
    , Random.int 0 Random.maxInt |> Random.generate NewId
    )


request : Requests -> Cmd Msg
request requests =
    Http.get
        { url = requests.baseUrl ++ scenarioPath ++ "?" ++ requests.id
        , expect = Http.expectString RequestResponse
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( model, msg ) of
        ( AwaitingId baseUrl, NewId id ) ->
            let
                started : Int
                started =
                    min maxOpen totalRequests

                requests : Requests
                requests =
                    { baseUrl = baseUrl
                    , id = String.fromInt id
                    , notStarted = totalRequests - started
                    , open = started
                    }
            in
            ( Requesting requests
            , List.repeat started (request requests) |> Cmd.batch
            )

        ( Requesting requests, RequestResponse httpResult ) ->
            case httpResult of
                Ok _ ->
                    if requests.notStarted > 0 then
                        -- one completed, so open the next
                        ( Requesting { requests | notStarted = requests.notStarted - 1 }
                        , request requests
                        )

                    else if requests.open > 1 then
                        ( Requesting { requests | open = requests.open - 1 }, Cmd.none )

                    else
                        -- the last one completed
                        ( Finishing
                        , Http.get
                            { url = requests.baseUrl ++ scenarioPath ++ "?result=" ++ requests.id
                            , expect = Http.expectString ResultResponse
                            }
                        )

                Err _ ->
                    ( Finishing, Err "a request failed" |> Ports.sendResult )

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

module EasyRacer.Scenario12 exposing (main)

-- Racer 1 retries its request after the Retry-After delay of each 503 response,
-- racer 2 is a plain request.
--
-- Elm has no task cancellation or finally blocks: the racers are states of the model.
-- Racer 1 is cancelled with Http.cancel on its tracker while its request is open,
-- and by moving it to Releasing while it waits to retry (a pending Process.sleep
-- can't be cancelled, so its RetryDue message is ignored once racer 1 has stopped).
-- Every way racer 1 stops (cancelled, failed, or won) goes through stopRacer1,
-- which is racer 1's cleanup and makes the release request. Racer 1 has only stopped
-- when the release response arrives, and the race is only over then, so the after
-- request is made from that response.

import Dict
import EasyRacer.Ports as Ports
import Http
import Platform exposing (Program)
import Process
import Random
import Task


type alias Flags =
    String


type Racer1
    = Attempting
    | WaitingToRetry
    | Releasing
    | Released


type Racer2
    = Requesting
    | Settled


type alias Race =
    { baseUrl : String
    , id : String
    , racer1 : Racer1
    , racer2 : Racer2
    , won : Bool
    }


type Model
    = AwaitingId String -- baseUrl
    | Racing Race
    | Finishing


type AttemptOutcome
    = AttemptSucceeded
    | RetryAfter Int -- seconds


type Msg
    = NewId Int
    | AttemptResponse (Result Http.Error AttemptOutcome)
    | RetryDue
    | ReleaseResponse (Result Http.Error String)
    | PlainResponse (Result Http.Error String)
    | AfterResponse (Result Http.Error String)


scenarioPath : String
scenarioPath =
    "/12"


attemptTracker : String
attemptTracker =
    "attempt"


plainTracker : String
plainTracker =
    "plain"


init : Flags -> ( Model, Cmd Msg )
init baseUrl =
    ( AwaitingId baseUrl
    , Random.int 0 Random.maxInt |> Random.generate NewId
    )



--
-- Racer 1: the retrying request
--


attemptRequest : Race -> Cmd Msg
attemptRequest race =
    let
        retryAfterSeconds : Http.Metadata -> Maybe Int
        retryAfterSeconds metadata =
            -- header names are case-insensitive
            metadata.headers
                |> Dict.foldl
                    (\name value found ->
                        if String.toLower name == "retry-after" then
                            String.toInt (String.trim value)

                        else
                            found
                    )
                    Nothing

        toOutcome : Http.Response String -> Result Http.Error AttemptOutcome
        toOutcome response =
            case response of
                Http.GoodStatus_ metadata _ ->
                    if metadata.statusCode == 200 then
                        Ok AttemptSucceeded

                    else
                        Err (Http.BadStatus metadata.statusCode)

                Http.BadStatus_ metadata _ ->
                    case ( metadata.statusCode, retryAfterSeconds metadata ) of
                        ( 503, Just seconds ) ->
                            Ok (RetryAfter seconds)

                        _ ->
                            Err (Http.BadStatus metadata.statusCode)

                Http.BadUrl_ url ->
                    Err (Http.BadUrl url)

                Http.Timeout_ ->
                    Err Http.Timeout

                Http.NetworkError_ ->
                    Err Http.NetworkError
    in
    Http.request
        { method = "GET"
        , headers = []
        , url = race.baseUrl ++ scenarioPath ++ "?attempt=" ++ race.id
        , body = Http.emptyBody
        , expect = Http.expectStringResponse AttemptResponse toOutcome
        , timeout = Nothing
        , tracker = Just attemptTracker
        }


{-| Racer 1's cleanup: stops it, whatever state it's in, and makes the release request.
-}
stopRacer1 : Race -> ( Race, Cmd Msg )
stopRacer1 race =
    let
        release : Cmd Msg
        release =
            Http.get
                { url = race.baseUrl ++ scenarioPath ++ "?release=" ++ race.id
                , expect = Http.expectString ReleaseResponse
                }
    in
    case race.racer1 of
        Attempting ->
            ( { race | racer1 = Releasing }
            , Cmd.batch [ Http.cancel attemptTracker, release ]
            )

        WaitingToRetry ->
            -- the pending retry sleep is ignored once stopped
            ( { race | racer1 = Releasing }, release )

        _ ->
            ( race, Cmd.none )


{-| The race is over once racer 1 has released and racer 2 has settled.
-}
finishIfOver : Race -> ( Model, Cmd Msg )
finishIfOver race =
    if race.racer1 == Released && race.racer2 == Settled then
        if race.won then
            ( Finishing
            , Http.get
                { url = race.baseUrl ++ scenarioPath ++ "?after=" ++ race.id
                , expect = Http.expectString AfterResponse
                }
            )

        else
            ( Finishing, Err "both racers failed" |> Ports.sendResult )

    else
        ( Racing race, Cmd.none )



--
-- The race
--


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case ( model, msg ) of
        ( AwaitingId baseUrl, NewId id ) ->
            let
                race : Race
                race =
                    { baseUrl = baseUrl
                    , id = String.fromInt id
                    , racer1 = Attempting
                    , racer2 = Requesting
                    , won = False
                    }
            in
            ( Racing race
            , Cmd.batch
                [ attemptRequest race
                , Http.request
                    { method = "GET"
                    , headers = []
                    , url = baseUrl ++ scenarioPath ++ "?" ++ race.id
                    , body = Http.emptyBody
                    , expect = Http.expectString PlainResponse
                    , timeout = Nothing
                    , tracker = Just plainTracker
                    }
                ]
            )

        -- Racer 1
        ( Racing race, AttemptResponse httpResult ) ->
            if race.racer1 /= Attempting then
                ( model, Cmd.none )

            else
                case httpResult of
                    Ok (RetryAfter seconds) ->
                        ( Racing { race | racer1 = WaitingToRetry }
                        , Process.sleep (toFloat (seconds * 1000))
                            |> Task.perform (\_ -> RetryDue)
                        )

                    Ok AttemptSucceeded ->
                        -- racer 1 won: cancel racer 2
                        let
                            ( stoppedRace, releaseCmd ) =
                                stopRacer1 { race | won = True, racer2 = Settled }
                        in
                        ( Racing stoppedRace
                        , Cmd.batch
                            [ if race.racer2 == Requesting then
                                Http.cancel plainTracker

                              else
                                Cmd.none
                            , releaseCmd
                            ]
                        )

                    Err _ ->
                        -- racer 1 failed, racer 2 is still in the race
                        stopRacer1 race |> Tuple.mapFirst Racing

        ( Racing race, RetryDue ) ->
            if race.racer1 /= WaitingToRetry then
                -- racer 1 was stopped while waiting
                ( model, Cmd.none )

            else
                let
                    retryingRace : Race
                    retryingRace =
                        { race | racer1 = Attempting }
                in
                ( Racing retryingRace, attemptRequest retryingRace )

        -- Racer 1 has stopped when its release response arrives
        ( Racing race, ReleaseResponse _ ) ->
            finishIfOver { race | racer1 = Released }

        -- Racer 2
        ( Racing race, PlainResponse httpResult ) ->
            if race.racer2 /= Requesting then
                ( model, Cmd.none )

            else
                case httpResult of
                    Ok _ ->
                        -- racer 2 won ("winner" is not the result): cancel racer 1
                        let
                            ( stoppedRace, releaseCmd ) =
                                stopRacer1 { race | won = True, racer2 = Settled }

                            -- racer 1 may have already failed and released
                            ( nextModel, afterCmd ) =
                                finishIfOver stoppedRace
                        in
                        ( nextModel, Cmd.batch [ releaseCmd, afterCmd ] )

                    Err _ ->
                        -- racer 1 is still in the race
                        finishIfOver { race | racer2 = Settled }

        -- After the race
        ( Finishing, AfterResponse httpResult ) ->
            ( model
            , httpResult
                |> Result.mapError (\_ -> "after request failed")
                |> Ports.sendResult
            )

        ( Finishing, _ ) ->
            -- a stopped racer's late message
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

open FSharp.Control.Reactive
open FSharpx.Control.Observable
open System
open System.Diagnostics
open System.Net
open System.Net.Http
open System.Reactive.Subjects
open System.Security.Cryptography

let scenario1 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/1"
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    Observable.merge req req |> Observable.take 1

let scenario2 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/2"
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)
        |> Observable.catch Observable.empty

    Observable.merge req req |> Observable.take 1

let scenario3 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/3"
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)
        |> Observable.catch Observable.empty

    Seq.replicate 10_000 req |> Observable.mergeSeq |> Observable.take 1

let scenario4 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/4"
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    let reqWithTimeout =
        req
        |> Observable.timeoutSpan (TimeSpan.FromSeconds 1.0)
        |> Observable.take 1
        |> Observable.catch Observable.empty

    Observable.merge req reqWithTimeout |> Observable.take 1

let scenario5 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/5"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    Observable.merge req req |> Observable.take 1

let scenario6 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/6"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    Observable.mergeSeq [ req; req; req ] |> Observable.take 1

let scenario7 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/7"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    let reqWithDelay =
        Observable.delay (TimeSpan.FromSeconds 3.0) (Observable.single ())
        |> Observable.bind (fun () -> req)

    Observable.merge req reqWithDelay |> Observable.take 1

type ResourceFactory(resource: IObservable<String>, close: IObservable<String>) =
    member this.resource = resource

    interface IDisposable with
        member this.Dispose() =
            close |> Async.AwaitObservable |> Async.RunSynchronously |> ignore

let scenario8 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req path =
        scenarioGet path
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    let reqOpen = req "/8?open"
    let reqUse id = req $"/8?use={id}"
    let reqClose id = req $"/8?close={id}"

    let reqRes =
        Observable.usingAsync
            (fun _ ->
                reqOpen
                |> Observable.map (fun id -> new ResourceFactory(reqUse id, reqClose id))
                |> Async.AwaitObservable)
            (fun res _ -> async { return res.resource })

    Observable.merge reqRes reqRes |> Observable.take 1

let scenario9 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/9"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    Seq.replicate 10 req |> Observable.mergeSeq |> Observable.fold (+) ""

let scenario10 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let id = Guid.NewGuid()
    let sha512 = SHA512.Create()
    let random = Random()
    let proc = Process.GetCurrentProcess()

    let blocking =
        Observable.repeatValue ()
        |> Observable.scanInit
            [| for _ in 0..512 do
                   yield (byte (random.Next 256)) |]
            (fun bytes _ -> sha512.ComputeHash(bytes))
        |> Observable.map BitConverter.ToString

    let blocker =
        scenarioGet $"/10?{id}"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    let rec reportProcessLoad (startWallTime: DateTime) (startCpuTime: TimeSpan) =
        let endWallTime = DateTime.Now
        let endCpuTime = proc.TotalProcessorTime

        let cpuLoad =
            endCpuTime.Add(startCpuTime.Negate()).TotalMilliseconds
            / endWallTime.Subtract(startWallTime).TotalMilliseconds
            * (double Environment.ProcessorCount)

        scenarioGet $"/10?{id}={cpuLoad}"
        |> Observable.bind (function
            | resp when resp.IsSuccessStatusCode ->
                resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync
            | resp when
                resp.StatusCode < HttpStatusCode.OK
                || resp.StatusCode >= HttpStatusCode.BadRequest
                ->
                Observable.single ($"bad HTTP status: {resp.StatusCode}")
            | resp ->
                Observable.delay (TimeSpan.FromSeconds 1.0) (Observable.single ())
                |> Observable.bind (fun () -> reportProcessLoad endWallTime endCpuTime))

    let reporter = reportProcessLoad DateTime.Now proc.TotalProcessorTime

    Observable.merge blocking blocker
    |> Observable.filter (fun text -> text = "")
    |> Observable.take 1
    |> Observable.merge (reporter)
    |> Observable.filter (fun text -> text <> "")
    |> Observable.take 1

let scenario11 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let req =
        scenarioGet "/11"
        |> Observable.bind (fun resp -> resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync)

    Observable.merge req req |> Observable.merge req |> Observable.take 1

let scenario12 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let id = Guid.NewGuid()

    let body (resp: HttpResponseMessage) =
        resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync

    // a 503 response is retried after its Retry-After delay; the delay is cancelled on disposal
    let rec attempt () : IObservable<string> =
        scenarioGet $"/12?attempt={id}"
        |> Observable.bind (fun resp ->
            let retryAfter = resp.Headers.RetryAfter

            if resp.IsSuccessStatusCode then
                body resp
            elif
                resp.StatusCode = HttpStatusCode.ServiceUnavailable
                && not (isNull retryAfter)
                && retryAfter.Delta.HasValue
            then
                Observable.timerSpan retryAfter.Delta.Value |> Observable.bind (fun _ -> attempt ())
            else
                Observable.throw (Exception "invalid response"))

    // when the retrying racer stops for any reason, including disposal, it makes the release request itself;
    // the racer has stopped when the release response arrives
    let released = new AsyncSubject<unit>()

    let release () =
        scenarioGet $"/12?release={id}"
        |> Observable.map ignore
        |> Observable.subscribeObserver released
        |> ignore

    let retryingRacer =
        attempt () |> Observable.catch Observable.empty |> Observable.finallyDo release

    let plainRacer =
        scenarioGet $"/12?{id}"
        |> Observable.filter (fun resp -> resp.IsSuccessStatusCode)
        |> Observable.bind body
        |> Observable.catch Observable.empty

    // the winner is discarded, and the after request waits until the loser has stopped
    Observable.merge retryingRacer plainRacer
    |> Observable.take 1
    |> Observable.bind (fun _ -> released)
    |> Observable.bind (fun () -> scenarioGet $"/12?after={id}" |> Observable.bind body)

let scenario13 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let id = Guid.NewGuid()

    let body (resp: HttpResponseMessage) =
        resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync

    let req = scenarioGet $"/13?{id}" |> Observable.bind body

    // at most 10 requests are subscribed at a time; the next one starts when one completes
    Seq.replicate 200 req
    |> Observable.mergeSeqMax 10
    |> Observable.ignoreElements
    |> Observable.concat (scenarioGet $"/13?result={id}" |> Observable.bind body)

let scenario14 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let id = Guid.NewGuid()

    let body (resp: HttpResponseMessage) =
        resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync

    // the timeout disposes the request, which cancels it and closes its connection, then retry requests the item again
    let item (num: int) =
        scenarioGet $"/14?{id}={num}"
        |> Observable.bind (fun resp ->
            if resp.IsSuccessStatusCode then
                body resp
            else
                Observable.throw (Exception "invalid response"))
        |> Observable.timeoutSpan (TimeSpan.FromSeconds 1.0)
        |> Observable.retry

    // at most 10 items are subscribed at a time, including their retries
    Seq.init 100 item
    |> Observable.mergeSeqMax 10
    |> Observable.ignoreElements
    |> Observable.concat (scenarioGet $"/14?result={id}" |> Observable.bind body)

let scenario15 (scenarioGet: string -> IObservable<HttpResponseMessage>) : IObservable<string> =
    let id = Guid.NewGuid()

    let body (resp: HttpResponseMessage) =
        resp.Content.ReadAsStringAsync() |> Async.AwaitTask |> Observable.ofAsync

    let req =
        scenarioGet $"/15?{id}"
        |> Observable.bind (fun resp ->
            if resp.IsSuccessStatusCode then
                body resp
            else
                Observable.throw (Exception "request failed"))

    // merge fails fast: the first error disposes the other requests, which cancels them;
    // the finally action runs once they've all been disposed
    let stopped = new AsyncSubject<unit>()

    let group =
        Seq.replicate 5 req
        |> Observable.mergeSeq
        |> Observable.finallyDo (fun () ->
            stopped.OnNext()
            stopped.OnCompleted())

    // the expected failure is discarded, and the result request waits until the group has stopped
    group
    |> Observable.ignoreElements
    |> Observable.catch Observable.empty
    |> Observable.concat (stopped |> Observable.bind (fun () -> scenarioGet $"/15?result={id}" |> Observable.bind body))

let scenarios: ((string -> IObservable<HttpResponseMessage>) -> IObservable<string>) array =
    [| scenario1
       scenario2
       scenario3
       scenario4
       scenario5
       scenario6
       scenario7
       scenario8
       scenario9
       scenario10
       scenario11
       scenario12
       scenario13
       scenario14
       scenario15 |]

let run (baseUrl: string) (selected: ((string -> IObservable<HttpResponseMessage>) -> IObservable<string>) seq) : IObservable<string> =
    let http = new HttpClient()

    let scenarioGet (path: string) : IObservable<HttpResponseMessage> =
        Observable.usingAsync
            (fun cancellation -> http.GetAsync(baseUrl + path, cancellation) |> Async.AwaitTask)
            (fun resp _ -> async { return Observable.single resp })

    selected
    |> Seq.map (fun scenario -> scenario scenarioGet)
    |> Observable.concatSeq

let await (results: IObservable<string>) =
    results
    |> Observable.last
    |> Async.AwaitObservable
    |> Async.RunSynchronously
    |> ignore

[<EntryPoint>]
let main args =
    match args with
    // With no arguments, runs all scenarios against http://localhost:8080
    | [||] ->
        run "http://localhost:8080" scenarios |> Observable.iter (printfn "%s") |> await
        0
    // With a scenario number and a base URL, runs that scenario and prints its result
    | [| num; baseUrl |] when fst (Int32.TryParse num) && int num >= 1 && int num <= scenarios.Length ->
        run (baseUrl.TrimEnd('/')) [ scenarios[int num - 1] ]
        |> Observable.iter (printfn "%s")
        |> await

        exit 0
    | _ ->
        eprintfn $"usage: EasyRacer [<scenario 1-{scenarios.Length}> <base url>]"
        2

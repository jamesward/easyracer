Elm with Platform.worker
------------------------

Elm implementation using "[The Elm Architecture](https://guide.elm-lang.org/architecture/)" (TEA).

TEA is Elm's built-in effect manager, for managing effects, such as the EasyRacer HTTP requests.

Elm is typically used for building web applications that run in the browser.
As EasyRacer is headless,
[`Platform.worker`](https://package.elm-lang.org/packages/elm/core/latest/Platform#worker)
allows us to use all of TEA's goodness without needing a web UI. 

For scenario 10, we have to fallback to JavaScript for:

- Obtaining the process load
- The reporter HTTP requests, specifically to handle the 302 response, since the native Elm
  HTTP client _always_ follow redirects. 

For scenario 12, the racers are states of the model. The retrying racer is cancelled with
`Http.cancel` while its request is open, or by being marked stopped while it waits to retry (its
pending `Process.sleep` is then ignored). Every way it stops goes through `stopRacer1`, which makes
the release request, and the after request is made when the release response arrives.

Scenarios 13 and 14 count the open requests in the model to keep at most 10 open. In scenario 14,
each attempt has its own tracker and a 1 second `Process.sleep`; a timed-out attempt is aborted
with `Http.cancel`, which closes its connection, and its item is requested again.

For scenario 15, the first failure cancels the other requests with `Http.cancel`. Elm gets no
notice when a cancellation has finished, so the result request is sent after a 100 ms wait.

Build (needs Elm 0.19.1 and Node.js):
```
for num in {1..15}; do
  elm make --optimize --output=app/EasyRacer/Scenario$num.js src/EasyRacer/Scenario$num.elm
done
npm install --no-fund
```

Run one scenario:
```
node run.js 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh node run.js
```

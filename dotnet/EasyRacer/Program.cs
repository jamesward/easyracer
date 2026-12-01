using System.Diagnostics;
using System.Globalization;
using System.Net;
using System.Security.Cryptography;

namespace EasyRacer;

// Each scenario is self-contained: code is intentionally NOT shared across scenarios.
// A scenario gets the shared HttpClient and its URL (the base URL and the scenario number).
public static class Program
{
    // Race 2 concurrent requests: the first successful response wins, and the loser is cancelled.
    static async Task<string> Scenario1(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = new List<Task<string>> { Request(), Request() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done; // every racer failed: rethrow the last failure
            }
        }
        finally
        {
            // cancelling a request closes its connection; wait until the losers have stopped
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' cancellations */ }
        }
    }

    // Race 2 concurrent requests, where one produces a connection error.
    static async Task<string> Scenario2(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = new List<Task<string>> { Request(), Request() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' failures and cancellations */ }
        }
    }

    // Race 10,000 concurrent requests, where one produces a connection error.
    static async Task<string> Scenario3(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = Enumerable.Range(0, 10_000).Select(_ => Request()).ToList();
        var pending = new HashSet<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' failures and cancellations */ }
        }
    }

    // Race 2 concurrent requests, one of them with a 1 second timeout.
    static async Task<string> Scenario4(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request(TimeSpan? timeout)
        {
            // the timeout cancels the request, which closes its connection
            using var requestCancel = CancellationTokenSource.CreateLinkedTokenSource(cancel.Token);
            if (timeout is { } t) requestCancel.CancelAfter(t);
            using var response = await http.GetAsync(url, requestCancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(requestCancel.Token);
        }

        var racers = new List<Task<string>> { Request(TimeSpan.FromSeconds(1)), Request(null) };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the timed out request */ }
        }
    }

    // Race 2 concurrent requests, where a non-200 response is a loser.
    static async Task<string> Scenario5(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = new List<Task<string>> { Request(), Request() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' failures and cancellations */ }
        }
    }

    // Race 3 concurrent requests, where a non-200 response is a loser.
    static async Task<string> Scenario6(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = new List<Task<string>> { Request(), Request(), Request() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' failures and cancellations */ }
        }
    }

    // Start a request, and if it hasn't won after 3 seconds, race it with a second one (hedging).
    static async Task<string> Scenario7(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            using var response = await http.GetAsync(url, cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        async Task<string> Hedge()
        {
            await Task.Delay(TimeSpan.FromSeconds(3), cancel.Token);
            return await Request();
        }

        var racers = new List<Task<string>> { Request(), Hedge() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the loser's cancellation */ }
        }
    }

    // Race 2 concurrent open, use and close sequences, where a non-20x "use" response is a loser.
    static async Task<string> Scenario8(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> OpenUseAndClose()
        {
            string id;
            using (var open = await http.GetAsync($"{url}?open", cancel.Token))
            {
                open.EnsureSuccessStatusCode();
                id = await open.Content.ReadAsStringAsync(cancel.Token);
            }

            try
            {
                using var use = await http.GetAsync($"{url}?use={id}", cancel.Token);
                use.EnsureSuccessStatusCode();
                return await use.Content.ReadAsStringAsync(cancel.Token);
            }
            finally
            {
                // the resource is closed even when this racer is cancelled, so the close request isn't
                using var close = await http.GetAsync($"{url}?close={id}");
                close.EnsureSuccessStatusCode();
            }
        }

        var racers = new List<Task<string>> { OpenUseAndClose(), OpenUseAndClose() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the loser's failure or cancellation */ }
        }
    }

    // Make 10 concurrent requests, and assemble the bodies of the 200 responses in the order they responded.
    static async Task<string> Scenario9(HttpClient http, string url)
    {
        var parts = new List<string>();

        async Task Request()
        {
            using var response = await http.GetAsync(url);
            if (response.StatusCode != HttpStatusCode.OK) return; // not part of the answer
            var body = await response.Content.ReadAsStringAsync();
            lock (parts) parts.Add(body);
        }

        await Task.WhenAll(Enumerable.Range(0, 10).Select(_ => Request()));
        return string.Concat(parts);
    }

    // Keep every core busy while a request is open, and report the process load every second.
    static async Task<string> Scenario10(HttpClient http, string url)
    {
        var id = Guid.NewGuid().ToString();
        // affinity and cgroup aware
        var cores = Environment.ProcessorCount;
        using var blockerDone = new CancellationTokenSource();
        using var cancelBlocker = new CancellationTokenSource();

        // Part 1: the blocking request; when its connection closes, the computation is cancelled
        async Task Blocker()
        {
            try
            {
                using var response = await http.GetAsync($"{url}?{id}", cancelBlocker.Token);
                Console.Error.WriteLine($"Scenario 10: blocker responded {(int)response.StatusCode}");
            }
            finally
            {
                await blockerDone.CancelAsync();
            }
        }

        // a dedicated thread per core, so the thread pool stays free for the requests
        var workers = Enumerable.Range(0, cores).Select(_ => Task.Factory.StartNew(() =>
        {
            var hash = RandomNumberGenerator.GetBytes(32);
            while (!blockerDone.IsCancellationRequested)
            {
                hash = SHA256.HashData(hash);
            }
        }, TaskCreationOptions.LongRunning)).ToList();
        var blocker = Blocker();

        // Part 2: every second, report the process load: CPU time / (wall time × cores)
        try
        {
            var process = Process.GetCurrentProcess();
            var lastCpu = process.TotalProcessorTime;
            var lastWall = Stopwatch.GetTimestamp();
            while (true)
            {
                await Task.Delay(TimeSpan.FromSeconds(1));
                process.Refresh();
                var cpu = process.TotalProcessorTime;
                var wall = Stopwatch.GetTimestamp();
                var load = (cpu - lastCpu).TotalSeconds / (Stopwatch.GetElapsedTime(lastWall, wall).TotalSeconds * cores);
                (lastCpu, lastWall) = (cpu, wall);

                using var response = await http.GetAsync($"{url}?{id}={load.ToString("F3", CultureInfo.InvariantCulture)}");
                var status = (int)response.StatusCode;
                var body = await response.Content.ReadAsStringAsync();
                if (status is >= 200 and < 300) return body;
                if (status is < 300 or >= 400) return $"load report failed with status {status}: {body}";
                // 30x: keep reporting
            }
        }
        finally
        {
            await cancelBlocker.CancelAsync();
            try { await blocker; } catch { /* the blocker's cancellation */ }
            await Task.WhenAll(workers);
        }
    }

    // Race a request with a race of 2 requests, where all the racers can fail.
    static async Task<string> Scenario11(HttpClient http, string url)
    {
        using var cancel = new CancellationTokenSource();

        async Task<string> Request(CancellationToken token)
        {
            using var response = await http.GetAsync(url, token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(token);
        }

        async Task<string> InnerRace()
        {
            // cancelled when the outer race is, or when the inner race is won
            using var innerCancel = CancellationTokenSource.CreateLinkedTokenSource(cancel.Token);
            var innerRacers = new List<Task<string>> { Request(innerCancel.Token), Request(innerCancel.Token) };
            var innerPending = new List<Task<string>>(innerRacers);
            try
            {
                while (true)
                {
                    var done = await Task.WhenAny(innerPending);
                    if (done.IsCompletedSuccessfully) return done.Result;
                    innerPending.Remove(done);
                    if (innerPending.Count == 0) return await done;
                }
            }
            finally
            {
                await innerCancel.CancelAsync();
                try { await Task.WhenAll(innerRacers); } catch { /* the losers' failures and cancellations */ }
            }
        }

        var racers = new List<Task<string>> { Request(cancel.Token), InnerRace() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (true)
            {
                var done = await Task.WhenAny(pending);
                if (done.IsCompletedSuccessfully) return done.Result;
                pending.Remove(done);
                if (pending.Count == 0) return await done;
            }
        }
        finally
        {
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the losers' failures and cancellations */ }
        }
    }

    // Race a request that's retried after the server's Retry-After delay with a plain request. The retrying racer
    // releases its resource when it stops, and the race isn't over until it has.
    static async Task<string> Scenario12(HttpClient http, string url)
    {
        var id = Guid.NewGuid().ToString();
        using var cancel = new CancellationTokenSource();

        async Task<string> Retrying()
        {
            try
            {
                while (true)
                {
                    using var response = await http.GetAsync($"{url}?attempt={id}", cancel.Token);
                    if (response.StatusCode == HttpStatusCode.OK)
                        return await response.Content.ReadAsStringAsync(cancel.Token);
                    if (response.StatusCode != HttpStatusCode.ServiceUnavailable || response.Headers.RetryAfter?.Delta is not { } delay)
                        throw new HttpRequestException($"unexpected attempt response {(int)response.StatusCode}");
                    // cancelling the race wakes this up, instead of letting it retry
                    await Task.Delay(delay, cancel.Token);
                }
            }
            finally
            {
                // cleanup, which runs when this racer is cancelled too, so the release request isn't
                using var release = await http.GetAsync($"{url}?release={id}");
                Console.Error.WriteLine($"Scenario 12: released, status {(int)release.StatusCode}");
            }
        }

        async Task<string> Plain()
        {
            using var response = await http.GetAsync($"{url}?{id}", cancel.Token);
            response.EnsureSuccessStatusCode();
            return await response.Content.ReadAsStringAsync(cancel.Token);
        }

        var racers = new List<Task<string>> { Retrying(), Plain() };
        var pending = new List<Task<string>>(racers);
        try
        {
            while (pending.Count > 0)
            {
                var done = await Task.WhenAny(pending);
                // the winner's body isn't used: the result comes from the after request
                if (done.IsCompletedSuccessfully) break;
                pending.Remove(done);
            }
        }
        finally
        {
            // cancel the loser, and wait until it, including its cleanup, has stopped
            await cancel.CancelAsync();
            try { await Task.WhenAll(racers); } catch { /* the loser's cancellation */ }
        }

        using var after = await http.GetAsync($"{url}?after={id}");
        return await after.Content.ReadAsStringAsync();
    }

    // Make 200 requests, with at most 10 open at a time.
    static async Task<string> Scenario13(HttpClient http, string url)
    {
        var id = Guid.NewGuid().ToString();
        using var permits = new SemaphoreSlim(10);
        // a failed request cancels the others
        using var cancel = new CancellationTokenSource();

        async Task Request()
        {
            try
            {
                using var response = await http.GetAsync($"{url}?{id}", cancel.Token);
                response.EnsureSuccessStatusCode();
                await response.Content.ReadAsStringAsync(cancel.Token);
            }
            catch
            {
                await cancel.CancelAsync();
                throw;
            }
            finally
            {
                permits.Release();
            }
        }

        var requests = new List<Task>();
        try
        {
            for (var i = 0; i < 200; i++)
            {
                // wait until fewer than 10 requests are open
                await permits.WaitAsync(cancel.Token);
                requests.Add(Request());
            }
        }
        finally
        {
            try { await Task.WhenAll(requests); }
            catch (Exception e) { Console.Error.WriteLine($"Scenario 13: {e.Message}"); }
        }

        using var result = await http.GetAsync($"{url}?result={id}");
        return await result.Content.ReadAsStringAsync();
    }

    // Request each item from 0 to 99, with at most 10 requests open at a time and a 1 second timeout for each,
    // requesting an item again when its request times out.
    static async Task<string> Scenario14(HttpClient http, string url)
    {
        var id = Guid.NewGuid().ToString();
        using var permits = new SemaphoreSlim(10);
        // a failed request cancels the others
        using var cancel = new CancellationTokenSource();

        async Task Item(int item)
        {
            try
            {
                while (true)
                {
                    await permits.WaitAsync(cancel.Token);
                    try
                    {
                        // the timeout cancels the request, which closes its connection, before the permit is released
                        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(cancel.Token);
                        timeout.CancelAfter(TimeSpan.FromSeconds(1));
                        using var response = await http.GetAsync($"{url}?{id}={item}", timeout.Token);
                        response.EnsureSuccessStatusCode();
                        await response.Content.ReadAsStringAsync(timeout.Token);
                        return;
                    }
                    catch (OperationCanceledException) when (!cancel.IsCancellationRequested)
                    {
                        Console.Error.WriteLine($"Scenario 14: item {item} timed out, requesting it again");
                    }
                    finally
                    {
                        permits.Release();
                    }
                }
            }
            catch
            {
                await cancel.CancelAsync();
                throw;
            }
        }

        try { await Task.WhenAll(Enumerable.Range(0, 100).Select(Item).ToList()); }
        catch (Exception e) { Console.Error.WriteLine($"Scenario 14: {e.Message}"); }

        using var result = await http.GetAsync($"{url}?result={id}");
        return await result.Content.ReadAsStringAsync();
    }

    // Make 5 concurrent requests that must all succeed: the first failure cancels the others.
    static async Task<string> Scenario15(HttpClient http, string url)
    {
        var id = Guid.NewGuid().ToString();
        using var cancel = new CancellationTokenSource();

        async Task<string> Request()
        {
            try
            {
                using var response = await http.GetAsync($"{url}?{id}", cancel.Token);
                response.EnsureSuccessStatusCode();
                return await response.Content.ReadAsStringAsync(cancel.Token);
            }
            catch
            {
                // the failure ends the group: cancel the other requests, which closes their connections
                await cancel.CancelAsync();
                throw;
            }
        }

        var requests = Enumerable.Range(0, 5).Select(_ => Request()).ToList();
        // wait until all the requests have stopped
        try { await Task.WhenAll(requests); }
        catch (Exception e) { Console.Error.WriteLine($"Scenario 15: group failed: {e.Message}"); }

        using var result = await http.GetAsync($"{url}?result={id}");
        return await result.Content.ReadAsStringAsync();
    }

    static readonly Func<HttpClient, string, Task<string>>[] Scenarios =
    [
        Scenario1, Scenario2, Scenario3, Scenario4, Scenario5, Scenario6, Scenario7, Scenario8,
        Scenario9, Scenario10, Scenario11, Scenario12, Scenario13, Scenario14, Scenario15,
    ];

    // With no arguments, runs all scenarios against http://localhost:8080
    // With a scenario number and a base URL, runs that scenario and prints its result
    public static async Task<int> Main(string[] args)
    {
        var baseUrl = "http://localhost:8080";
        var selected = Enumerable.Range(1, Scenarios.Length).ToList();
        if (args.Length == 2 && int.TryParse(args[0], out var num) && num >= 1 && num <= Scenarios.Length)
        {
            baseUrl = args[1].TrimEnd('/');
            selected = [num];
        }
        else if (args.Length != 0)
        {
            Console.Error.WriteLine($"usage: EasyRacer [<scenario 1-{Scenarios.Length}> <base url>]");
            return 2;
        }

        // library settings only: no overall timeout (scenarios time out themselves), and 30x responses are returned
        using var http = new HttpClient(new SocketsHttpHandler { AllowAutoRedirect = false })
        {
            Timeout = Timeout.InfiniteTimeSpan,
        };

        foreach (var n in selected)
        {
            Console.WriteLine(await Scenarios[n - 1](http, $"{baseUrl}/{n}"));
        }

        // exit right away, even if some tasks or connections are still around
        Console.Out.Flush();
        Environment.Exit(0);
        return 0;
    }
}

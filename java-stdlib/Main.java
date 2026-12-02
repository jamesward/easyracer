import com.sun.management.OperatingSystemMXBean;

import java.io.IOException;
import java.lang.management.ManagementFactory;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorCompletionService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.stream.Collectors;

// Easy Racer with only the JDK's java.util.concurrent: ExecutorService, Future and friends, no StructuredTaskScope.
//
// The idiom every scenario uses: an ExecutorService opened in try-with-resources. `invokeAny` races tasks, returns
// the first successful result and cancels (interrupts) the others; `close()` then waits until every task has
// stopped, so a scenario never returns while one of its tasks is still running. Interrupting a thread blocked in
// HttpClient.send cancels the request and closes its connection.
//
// Run one scenario: java Main.java <scenario number> <base url>
public class Main {

    // Race 2 concurrent requests
    static String scenario1(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 1, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, req));
        }
    }

    // Race 2 concurrent requests, where one produces a connection error
    static String scenario2(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 2, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, req));
        }
    }

    // Race 10,000 concurrent requests, where one produces a connection error
    static String scenario3(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 3, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(Collections.nCopies(10_000, req));
        }
    }

    // Race 2 concurrent requests but 1 of them should have a 1 second timeout
    static String scenario4(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 4, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        // invokeAny with a timeout cancels the request when the time is up, and close() waits for it to stop
        Callable<String> reqWithTimeout = () -> {
            try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
                return executor.invokeAny(List.of(req), 1, TimeUnit.SECONDS);
            }
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, reqWithTimeout));
        }
    }

    // Race 2 concurrent requests where a non-200 response is a loser
    static String scenario5(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 5, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, req));
        }
    }

    // Race 3 concurrent requests where a non-200 response is a loser
    static String scenario6(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 6, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, req, req));
        }
    }

    // Start a request, wait at least 3 seconds then start a second request (hedging)
    static String scenario7(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 7, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        Callable<String> hedge = () -> {
            Thread.sleep(3_000);
            return req.call();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, hedge));
        }
    }

    // Race 2 concurrent requests that "use" a resource which is obtained and released through other requests
    static String scenario8(HttpClient client, String base) throws Exception {
        interface Get { String apply(String query) throws Exception; }
        Get get = query -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 8, query)).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        Callable<String> racer = () -> {
            var id = get.apply("open");
            try {
                return get.apply("use=" + id);
            } finally {
                // close even when this racer is cancelled: clear the interrupt so the request isn't cancelled too
                var interrupted = Thread.interrupted();
                try {
                    get.apply("close=" + id);
                } finally {
                    if (interrupted) Thread.currentThread().interrupt();
                }
            }
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(racer, racer));
        }
    }

    // Make 10 concurrent requests where some return a 200 response with part of the answer, and the others don't
    static String scenario9(HttpClient client, String base) throws Exception {
        record Part(String body, long at) {}
        Callable<Part> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 9, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return new Part(response.body(), System.nanoTime());
        };
        List<Future<Part>> futures;
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            futures = executor.invokeAll(Collections.nCopies(10, req));
        }
        return futures.stream()
                .filter(future -> future.state() == Future.State.SUCCESS)
                .map(Future::resultNow)
                .sorted(Comparator.comparingLong(Part::at))
                .map(Part::body)
                .collect(Collectors.joining());
    }

    // A computationally heavy task run in parallel to another task, and then cancelled
    static String scenario10(HttpClient client, String base) throws Exception {
        var id = UUID.randomUUID().toString();
        var cores = Runtime.getRuntime().availableProcessors();
        var os = (OperatingSystemMXBean) ManagementFactory.getOperatingSystemMXBean();

        // platform threads for the CPU work, one per core, so it can't starve the virtual threads doing the I/O
        try (var tasks = Executors.newVirtualThreadPerTaskExecutor();
             var cpu = Executors.newFixedThreadPool(cores)) {

            // Part 1: keep every core busy while the request is open, and stop when it closes
            Future<?> blocker = tasks.submit(() -> {
                for (var i = 0; i < cores; i++) {
                    cpu.submit(() -> {
                        var digest = MessageDigest.getInstance("SHA-512");
                        var bytes = new byte[64];
                        while (!Thread.currentThread().isInterrupted()) {
                            bytes = digest.digest(bytes);
                        }
                        return null;
                    });
                }
                try {
                    client.send(HttpRequest.newBuilder(url(base, 10, id)).build(), HttpResponse.BodyHandlers.discarding());
                } finally {
                    cpu.shutdownNow();
                }
                return null;
            });

            // Part 2: every second, report the process load (CPU time used / CPU time available) until a 20x
            try {
                var lastCpu = os.getProcessCpuTime();
                var lastWall = System.nanoTime();
                while (true) {
                    Thread.sleep(1_000);
                    var cpuTime = os.getProcessCpuTime();
                    var wall = System.nanoTime();
                    var load = Math.min(1.0, (double) (cpuTime - lastCpu) / ((wall - lastWall) * (double) cores));
                    lastCpu = cpuTime;
                    lastWall = wall;
                    var response = client.send(HttpRequest.newBuilder(url(base, 10, id + "=" + load)).build(), HttpResponse.BodyHandlers.ofString());
                    var status = response.statusCode();
                    if (status >= 200 && status < 300) return response.body();
                    if (status < 300 || status >= 400) throw new IOException("status " + status + ": " + response.body());
                }
            } finally {
                blocker.cancel(true);
                cpu.shutdownNow();
            }
        }
    }

    // Race a request with another race of 2 requests, where all of them fail but the outer one
    static String scenario11(HttpClient client, String base) throws Exception {
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 11, "")).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        Callable<String> innerRace = () -> {
            try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
                return executor.invokeAny(List.of(req, req));
            }
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            return executor.invokeAny(List.of(req, innerRace));
        }
    }

    // A racer that's waiting to retry is cancelled, and the code after the race waits for its cleanup
    static String scenario12(HttpClient client, String base) throws Exception {
        var id = UUID.randomUUID().toString();
        Callable<String> retrying = () -> {
            try {
                while (true) {
                    var response = client.send(HttpRequest.newBuilder(url(base, 12, "attempt=" + id)).build(), HttpResponse.BodyHandlers.ofString());
                    if (response.statusCode() == 503) {
                        var seconds = response.headers().firstValueAsLong("Retry-After").orElse(1);
                        Thread.sleep(seconds * 1_000);
                    } else if (response.statusCode() == 200) {
                        return response.body();
                    } else {
                        throw new IOException("status " + response.statusCode());
                    }
                }
            } finally {
                // the release runs even when this racer is cancelled: clear the interrupt so it isn't cancelled too
                var interrupted = Thread.interrupted();
                try {
                    client.send(HttpRequest.newBuilder(url(base, 12, "release=" + id)).build(), HttpResponse.BodyHandlers.discarding());
                } finally {
                    if (interrupted) Thread.currentThread().interrupt();
                }
            }
        };
        Callable<String> plain = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 12, id)).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        // close() waits for the cancelled racer's release to finish, so the race is over before `after` is sent
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            executor.invokeAny(List.of(retrying, plain));
        }
        return client.send(HttpRequest.newBuilder(url(base, 12, "after=" + id)).build(), HttpResponse.BodyHandlers.ofString()).body();
    }

    // Bounded concurrency: 200 requests, at most 10 open at a time
    static String scenario13(HttpClient client, String base) throws Exception {
        var id = UUID.randomUUID().toString();
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 13, id)).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        // a pool of 10 threads runs at most 10 requests at once, and starts the next as soon as one finishes
        List<Future<String>> futures;
        try (var pool = Executors.newFixedThreadPool(10, Thread.ofVirtual().factory())) {
            futures = pool.invokeAll(Collections.nCopies(200, req));
        }
        for (var future : futures) future.get();
        return client.send(HttpRequest.newBuilder(url(base, 13, "result=" + id)).build(), HttpResponse.BodyHandlers.ofString()).body();
    }

    // Bounded concurrency with timeouts: items 0 to 99, at most 10 open at a time, each request with a 1s timeout
    static String scenario14(HttpClient client, String base) throws Exception {
        var id = UUID.randomUUID().toString();
        var items = new ArrayList<Callable<Void>>();
        for (var item = 0; item < 100; item++) {
            var request = HttpRequest.newBuilder(url(base, 14, id + "=" + item)).build();
            Callable<String> req = () -> {
                var response = client.send(request, HttpResponse.BodyHandlers.ofString());
                if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
                return response.body();
            };
            items.add(() -> {
                while (true) {
                    // a timeout cancels the request, and close() waits for it to stop before the item is requested again
                    try (var attempt = Executors.newVirtualThreadPerTaskExecutor()) {
                        attempt.invokeAny(List.of(req), 1, TimeUnit.SECONDS);
                        return null;
                    } catch (TimeoutException e) {
                        // ask for this item again
                    }
                }
            });
        }
        List<Future<Void>> futures;
        try (var pool = Executors.newFixedThreadPool(10, Thread.ofVirtual().factory())) {
            futures = pool.invokeAll(items);
        }
        for (var future : futures) future.get();
        return client.send(HttpRequest.newBuilder(url(base, 14, "result=" + id)).build(), HttpResponse.BodyHandlers.ofString()).body();
    }

    // 5 concurrent requests that must all succeed: the first failure cancels the others and ends the group
    static String scenario15(HttpClient client, String base) throws Exception {
        var id = UUID.randomUUID().toString();
        Callable<String> req = () -> {
            var response = client.send(HttpRequest.newBuilder(url(base, 15, id)).build(), HttpResponse.BodyHandlers.ofString());
            if (response.statusCode() != 200) throw new IOException("status " + response.statusCode());
            return response.body();
        };
        try (var executor = Executors.newVirtualThreadPerTaskExecutor()) {
            var completed = new ExecutorCompletionService<String>(executor);
            for (var i = 0; i < 5; i++) completed.submit(req);
            try {
                for (var i = 0; i < 5; i++) completed.take().get();
            } catch (ExecutionException e) {
                System.err.println("group failed: " + e.getCause());
            } finally {
                executor.shutdownNow(); // cancels the requests still open; close() waits for them to stop
            }
        }
        return client.send(HttpRequest.newBuilder(url(base, 15, "result=" + id)).build(), HttpResponse.BodyHandlers.ofString()).body();
    }

    // URL assembly, shared by every scenario
    static URI url(String base, int scenario, String query) {
        return URI.create(base + "/" + scenario + (query.isEmpty() ? "" : "?" + query));
    }

    public static void main(String[] args) {
        if (args.length != 2) {
            System.err.println("usage: java Main.java <scenario 1-15> <base url>");
            System.exit(2);
        }
        var base = args[1].replaceAll("/+$", "");
        // one HTTP/1.1 client for the run: one connection per request, so cancelling a request closes its connection
        var client = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build();
        try {
            var result = switch (Integer.parseInt(args[0])) {
                case 1 -> scenario1(client, base);
                case 2 -> scenario2(client, base);
                case 3 -> scenario3(client, base);
                case 4 -> scenario4(client, base);
                case 5 -> scenario5(client, base);
                case 6 -> scenario6(client, base);
                case 7 -> scenario7(client, base);
                case 8 -> scenario8(client, base);
                case 9 -> scenario9(client, base);
                case 10 -> scenario10(client, base);
                case 11 -> scenario11(client, base);
                case 12 -> scenario12(client, base);
                case 13 -> scenario13(client, base);
                case 14 -> scenario14(client, base);
                case 15 -> scenario15(client, base);
                default -> throw new IllegalArgumentException("unknown scenario " + args[0]);
            };
            System.out.println(result);
            System.exit(0);
        } catch (Exception e) {
            e.printStackTrace();
            System.exit(1);
        }
    }
}

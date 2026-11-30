import com.sun.management.OperatingSystemMXBean;

import java.io.IOException;
import java.lang.management.ManagementFactory;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.time.Instant;
import java.util.Comparator;
import java.util.List;
import java.util.Random;
import java.util.UUID;
import java.util.concurrent.*;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

// Note: Intentionally, code is not shared across scenarios
public class Main {

    @SuppressWarnings("preview")
    static class Scenarios {
        private final URI url;
        private final HttpClient client;

        Scenarios(URI url) {
            this.url = url;
            this.client = HttpClient.newHttpClient();
        }

        public String scenario1() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/1")).build();
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                return scope.join().body();
            }
        }


        public String scenario2() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/2")).build();
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                return scope.join().body();
            }
        }


        public String scenario3() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/3")).build();
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                IntStream.rangeClosed(1, 10_000)
                        .forEach(_ ->
                                scope.fork(() ->
                                        client.send(req, HttpResponse.BodyHandlers.ofString())
                                )
                        );

                return scope.join().body();
            }
        }


        public String scenario4() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/4")).build();
            try (var outer = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>anySuccessfulResultOrThrow())) {
                outer.fork(() -> {
                    try (var inner = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>anySuccessfulResultOrThrow(), cf -> cf.withTimeout(Duration.ofSeconds(1)))) {
                        inner.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()).body());
                        return inner.join();
                    }
                });

                outer.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()).body());

                return outer.join();
            }
        }


        public String scenario5() throws InterruptedException {
            class Req {
                final HttpRequest req = HttpRequest.newBuilder(url.resolve("/5")).build();

                HttpResponse<String> make() throws Exception {
                    var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                    if (resp.statusCode() == 200) {
                        return resp;
                    } else {
                        throw new Exception("invalid response");
                    }
                }
            }

            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> new Req().make());
                scope.fork(() -> new Req().make());
                return scope.join().body();
            }
        }


        public String scenario6() throws InterruptedException {
            class Req {
                final HttpRequest req = HttpRequest.newBuilder(url.resolve("/6")).build();

                HttpResponse<String> make() throws Exception {
                    var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                    if (resp.statusCode() == 200) {
                        return resp;
                    } else {
                        throw new Exception("invalid response");
                    }
                }
            }

            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> new Req().make());
                scope.fork(() -> new Req().make());
                scope.fork(() -> new Req().make());
                return scope.join().body();
            }
        }


        public String scenario7() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/7")).build();
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                scope.fork(() -> {
                    Thread.sleep(3000);
                    return client.send(req, HttpResponse.BodyHandlers.ofString());
                });
                return scope.join().body();
            }
        }


        public String scenario8() throws InterruptedException {
            class Req implements AutoCloseable {
                final HttpRequest openReq =
                        HttpRequest.newBuilder(url.resolve("/8?open")).build();
                final Function<String, HttpRequest> useReq = (id) ->
                        HttpRequest.newBuilder(url.resolve("/8?use=" + id)).build();
                final Function<String, HttpRequest> closeReq = (id) ->
                        HttpRequest.newBuilder(url.resolve("/8?close=" + id)).build();

                final String id;

                public Req() throws IOException, InterruptedException {
                    id = client.send(openReq, HttpResponse.BodyHandlers.ofString()).body();
                }

                HttpResponse<String> make() throws Exception {
                    var resp = client.send(useReq.apply(id), HttpResponse.BodyHandlers.ofString());
                    if (resp.statusCode() == 200) {
                        return resp;
                    } else {
                        throw new Exception("invalid response");
                    }
                }

                @Override
                public void close() throws IOException, InterruptedException {
                    client.send(closeReq.apply(id), HttpResponse.BodyHandlers.ofString()).body();
                }
            }

            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                scope.fork(() -> {
                    try (var req = new Req()) {
                        return req.make();
                    }
                });
                scope.fork(() -> {
                    try (var req = new Req()) {
                        return req.make();
                    }
                });

                return scope.join().body();
            }
        }

        public String scenario9() throws InterruptedException {
            record TimedResponse(Instant instant, HttpResponse<String> response) { }

            final HttpRequest req = HttpRequest.newBuilder(url.resolve("/9")).build();
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<TimedResponse>allSuccessfulOrThrow())) {
                IntStream.rangeClosed(1, 10).forEach(_ ->
                        scope.fork(() -> {
                            var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                            return new TimedResponse(Instant.now(), resp);
                        })
                );

                return scope.join()
                        .map(StructuredTaskScope.Subtask::get)
                        .filter(r -> r.response.statusCode() == 200)
                        .sorted(Comparator.comparing(TimedResponse::instant))
                        .map(r -> r.response.body())
                        .collect(Collectors.joining());
            }
        }

        public String scenario10() throws InterruptedException {
            var id = UUID.randomUUID().toString();

            Supplier<String> blocker = () -> {
                try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                    var req = HttpRequest.newBuilder(url.resolve("/10?" + id)).build();
                    var messageDigest = MessageDigest.getInstance("SHA-512");

                    scope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                    scope.fork(() -> {
                        var result = new byte[512];
                        new Random().nextBytes(result);
                        while (!Thread.interrupted())
                            result = messageDigest.digest(result);
                        return null;
                    });
                    return scope.join().body();
                } catch (InterruptedException | NoSuchAlgorithmException e) {
                    throw new RuntimeException(e);
                }
            };

            class Recursive<I> {
                public I func;
            }

            Recursive<Supplier<String>> recursive = new Recursive<>();
            recursive.func = () -> {
                var osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean.class);
                var load = osBean.getProcessCpuLoad() * osBean.getAvailableProcessors();
                var req = HttpRequest.newBuilder(url.resolve("/10?" + id + "=" + load)).build();
                try {
                    var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                    if ((resp.statusCode() >= 200) && (resp.statusCode() < 300)) {
                        return resp.body();
                    } else if ((resp.statusCode() >= 300) && (resp.statusCode() < 400)) {
                        Thread.sleep(1000);
                        return recursive.func.get();
                    } else {
                        throw new RuntimeException(resp.body());
                    }
                } catch (IOException | InterruptedException e) {
                    throw new RuntimeException(e);
                }
            };

            try (var scope = StructuredTaskScope.open()) {
                scope.fork(blocker::get);
                var task = scope.fork(recursive.func::get);
                scope.join();
                return task.get();
            }
        }

        public String scenario11() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/11")).build();

            try (var outerScope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                outerScope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                outerScope.fork(() -> {
                    try (var innerScope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>anySuccessfulResultOrThrow())) {
                        innerScope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                        innerScope.fork(() -> client.send(req, HttpResponse.BodyHandlers.ofString()));
                        return innerScope.join();
                    }
                });
                return outerScope.join().body();
            }
        }

        public String scenario12() throws Exception {
            var id = UUID.randomUUID().toString();

            Callable<String> retrying = () -> {
                try {
                    while (true) {
                        var req = HttpRequest.newBuilder(url.resolve("/12?attempt=" + id)).build();
                        var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                        var retryAfter = resp.headers().firstValue("Retry-After");
                        if (resp.statusCode() == 200) {
                            return resp.body();
                        } else if (resp.statusCode() == 503 && retryAfter.isPresent()) {
                            // interrupted when this racer loses
                            Thread.sleep(Duration.ofSeconds(Long.parseLong(retryAfter.get())));
                        } else {
                            throw new Exception("invalid response");
                        }
                    }
                } finally {
                    // the cleanup has stopped when this request's response arrives
                    var releaseReq = HttpRequest.newBuilder(url.resolve("/12?release=" + id)).build();
                    client.send(releaseReq, HttpResponse.BodyHandlers.ofString());
                }
            };

            Callable<String> plain = () -> {
                var req = HttpRequest.newBuilder(url.resolve("/12?" + id)).build();
                var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                if (resp.statusCode() == 200) {
                    return resp.body();
                } else {
                    throw new Exception("invalid response");
                }
            };

            // the scope doesn't close until the loser, including its cleanup, has stopped
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>anySuccessfulResultOrThrow())) {
                scope.fork(retrying);
                scope.fork(plain);
                scope.join();
            }

            var afterReq = HttpRequest.newBuilder(url.resolve("/12?after=" + id)).build();
            return client.send(afterReq, HttpResponse.BodyHandlers.ofString()).body();
        }

        public String scenario13() throws Exception {
            var id = UUID.randomUUID().toString();
            var req = HttpRequest.newBuilder(url.resolve("/13?" + id)).build();
            var permits = new Semaphore(10);

            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<HttpResponse<String>>allSuccessfulOrThrow())) {
                for (int i = 0; i < 200; i++) {
                    // wait until fewer than 10 requests are open
                    permits.acquire();
                    scope.fork(() -> {
                        try {
                            return client.send(req, HttpResponse.BodyHandlers.ofString());
                        } finally {
                            permits.release();
                        }
                    });
                }
                scope.join();
            }

            var resultReq = HttpRequest.newBuilder(url.resolve("/13?result=" + id)).build();
            return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
        }

        public String scenario14() throws Exception {
            var id = UUID.randomUUID().toString();
            var permits = new Semaphore(10);

            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>allSuccessfulOrThrow())) {
                for (int item = 0; item < 100; item++) {
                    var req = HttpRequest.newBuilder(url.resolve("/14?" + id + "=" + item)).build();
                    scope.fork(() -> {
                        while (true) {
                            permits.acquire();
                            // the timeout cancels the request, which closes its connection
                            try (var attempt = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>anySuccessfulResultOrThrow(), cf -> cf.withTimeout(Duration.ofSeconds(1)))) {
                                attempt.fork(() -> {
                                    var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                                    if (resp.statusCode() == 200) {
                                        return resp.body();
                                    } else {
                                        throw new Exception("invalid response");
                                    }
                                });
                                return attempt.join();
                            } catch (StructuredTaskScope.TimeoutException e) {
                                // request the item again
                            } finally {
                                permits.release();
                            }
                        }
                    });
                }
                scope.join();
            }

            var resultReq = HttpRequest.newBuilder(url.resolve("/14?result=" + id)).build();
            return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
        }

        public String scenario15() throws Exception {
            var id = UUID.randomUUID().toString();
            var req = HttpRequest.newBuilder(url.resolve("/15?" + id)).build();

            // a failed request fails the scope, which cancels the other requests and waits for them to stop
            try (var scope = StructuredTaskScope.open(StructuredTaskScope.Joiner.<String>allSuccessfulOrThrow())) {
                for (int i = 0; i < 5; i++) {
                    scope.fork(() -> {
                        var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                        if (resp.statusCode() == 200) {
                            return resp.body();
                        } else {
                            throw new Exception("request failed");
                        }
                    });
                }
                scope.join();
            } catch (StructuredTaskScope.FailedException e) {
                // expected: one of the requests fails
            }

            var resultReq = HttpRequest.newBuilder(url.resolve("/15?result=" + id)).build();
            return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
        }

        String scenario(int num) throws Exception {
            return switch (num) {
                case 1 -> scenario1();
                case 2 -> scenario2();
                case 3 -> scenario3();
                case 4 -> scenario4();
                case 5 -> scenario5();
                case 6 -> scenario6();
                case 7 -> scenario7();
                case 8 -> scenario8();
                case 9 -> scenario9();
                case 10 -> scenario10();
                case 11 -> scenario11();
                case 12 -> scenario12();
                case 13 -> scenario13();
                case 14 -> scenario14();
                case 15 -> scenario15();
                default -> throw new IllegalArgumentException("Unknown scenario: " + num);
            };
        }

        List<String> results() throws Exception {
            return List.of(scenario1(), scenario2(), scenario3(), scenario4(), scenario5(), scenario6(), scenario7(), scenario8(), scenario9(), scenario10(), scenario11(), scenario12(), scenario13(), scenario14(), scenario15());
//            return List.of(scenario9());
        }
    }

    // With no arguments, runs all scenarios against http://localhost:8080
    // With a scenario number and a base URL, runs that scenario and prints its result
    void main(String[] args) throws Exception {
        if (args.length == 2) {
            var scenarios = new Scenarios(new URI(args[1]));
            System.out.println(scenarios.scenario(Integer.parseInt(args[0])));
        } else if (args.length == 0) {
            var scenarios = new Scenarios(new URI("http://localhost:8080"));
            scenarios.results().forEach(System.out::println);
        } else {
            System.err.println("usage: java-loom [<scenario 1-15> <base url>]");
            System.exit(2);
        }
    }

}

import com.softwaremill.jox.structured.JoxScopeExecutionException;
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
import java.util.*;
import java.util.concurrent.*;
import java.util.function.Function;
import java.util.function.Supplier;

import static com.softwaremill.jox.structured.Par.par;
import static com.softwaremill.jox.structured.Par.parLimit;
import static com.softwaremill.jox.structured.Race.race;
import static com.softwaremill.jox.structured.Race.timeout;
import static com.softwaremill.jox.structured.Scopes.supervised;

// Note: Intentionally, code is not shared across scenarios
public class Main {

    static class Scenarios {
        private final URI url;
        private final HttpClient client;

        Scenarios(URI url) {
            this.url = url;
            this.client = HttpClient.newHttpClient();
        }

        public String scenario1() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/1")).build();
            return race(
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString())
            ).body();
        }


        public String scenario2() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/2")).build();
            return race(
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString())
            ).body();
        }


        public String scenario3() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/3")).build();
            List<Callable<HttpResponse<String>>> reqs =
                    Collections.nCopies(10_000, () ->
                        client.send(req, HttpResponse.BodyHandlers.ofString())
                    );
            return race(reqs).body();
        }


        public String scenario4() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/4")).build();
            return race(
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                    () -> timeout(1000, () -> client.send(req, HttpResponse.BodyHandlers.ofString()))
            ).body();
        }


        public String scenario5() throws InterruptedException {
            final HttpRequest req = HttpRequest.newBuilder(url.resolve("/5")).build();
            Callable<HttpResponse<String>> makeReq = () -> {
                var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                if (resp.statusCode() == 200) {
                    return resp;
                } else {
                    throw new Exception("invalid response");
                }
            };

            return race(makeReq, makeReq).body();
        }


        public String scenario6() throws InterruptedException {
            final HttpRequest req = HttpRequest.newBuilder(url.resolve("/6")).build();
            Callable<HttpResponse<String>> makeReq = () -> {
                var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                if (resp.statusCode() == 200) {
                    return resp;
                } else {
                    throw new Exception("invalid response");
                }
            };

            return race(makeReq, makeReq, makeReq).body();
        }


        public String scenario7() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/7")).build();
            return race(
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                    () -> {
                        Thread.sleep(3000);
                        return client.send(req, HttpResponse.BodyHandlers.ofString());
                    }
            ).body();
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

            return race(
                    () -> {
                        try (var req = new Req()) {
                            return req.make();
                        }
                    },
                    () -> {
                        try (var req = new Req()) {
                            return req.make();
                        }
                    }
            ).body();
        }


        public String scenario9() throws InterruptedException {
            record TimedResponse(Instant instant, HttpResponse<String> response) { }

            final HttpRequest req = HttpRequest.newBuilder(url.resolve("/9")).build();

            List<Callable<TimedResponse>> reqs =
                    Collections.nCopies(10, () -> {
                                var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                                return new TimedResponse(Instant.now(), resp);
                            }
                    );

            var all = par(reqs);

            return all.stream()
                    .filter(r -> r.response.statusCode() == 200)
                    .sorted(Comparator.comparing(TimedResponse::instant)).collect(
                            StringBuilder::new,
                            (acc, timedResponse) -> acc.append(timedResponse.response.body()),
                            StringBuilder::append
                    ).toString();
        }


        public String scenario10() throws InterruptedException {
            var id = UUID.randomUUID().toString();

            Supplier<String> blocker = () -> {
                try {
                    var req = HttpRequest.newBuilder(url.resolve("/10?" + id)).build();
                    var messageDigest = MessageDigest.getInstance("SHA-512");

                    return race(
                            () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                            () -> {
                                var result = new byte[512];
                                new Random().nextBytes(result);
                                while (!Thread.interrupted())
                                    result = messageDigest.digest(result);
                                return null;
                            }
                    ).body();
                }
                catch (InterruptedException | NoSuchAlgorithmException e) {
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
                    }
                    else if ((resp.statusCode() >= 300) && (resp.statusCode() < 400)) {
                        Thread.sleep(1000);
                        return recursive.func.get();
                    }
                    else {
                        throw new RuntimeException(resp.body());
                    }
                } catch (IOException | InterruptedException e) {
                    throw new RuntimeException(e);
                }
            };

            return supervised(scope -> {
                scope.fork(blocker::get);
                return scope.fork(recursive.func::get).join();
            });
        }


        public String scenario11() throws InterruptedException {
            var req = HttpRequest.newBuilder(url.resolve("/11")).build();
            return race(
                    () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                    () -> race(
                            () -> client.send(req, HttpResponse.BodyHandlers.ofString()),
                            () -> client.send(req, HttpResponse.BodyHandlers.ofString())
                    )
            ).body();
        }


        public String scenario12() throws InterruptedException {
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

            // race returns once the loser has been interrupted and has completed, so its release has been made
            race(retrying, plain);

            var afterReq = HttpRequest.newBuilder(url.resolve("/12?after=" + id)).build();
            try {
                return client.send(afterReq, HttpResponse.BodyHandlers.ofString()).body();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }


        public String scenario13() throws InterruptedException {
            var id = UUID.randomUUID().toString();
            var req = HttpRequest.newBuilder(url.resolve("/13?" + id)).build();

            List<Callable<HttpResponse<String>>> reqs =
                    Collections.nCopies(200, () ->
                            client.send(req, HttpResponse.BodyHandlers.ofString())
                    );

            // at most 10 requests run at once; the next starts as soon as one completes
            parLimit(10, reqs);

            var resultReq = HttpRequest.newBuilder(url.resolve("/13?result=" + id)).build();
            try {
                return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }


        public String scenario14() throws InterruptedException {
            var id = UUID.randomUUID().toString();

            List<Callable<String>> items = new ArrayList<>();
            for (int item = 0; item < 100; item++) {
                var req = HttpRequest.newBuilder(url.resolve("/14?" + id + "=" + item)).build();
                items.add(() -> {
                    while (true) {
                        try {
                            // the timeout interrupts the request, which cancels it and closes its connection
                            return timeout(1000, () -> {
                                var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                                if (resp.statusCode() == 200) {
                                    return resp.body();
                                } else {
                                    throw new Exception("invalid response");
                                }
                            });
                        } catch (TimeoutException e) {
                            // request the item again
                        }
                    }
                });
            }

            // at most 10 items are requested at once
            parLimit(10, items);

            var resultReq = HttpRequest.newBuilder(url.resolve("/14?result=" + id)).build();
            try {
                return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }


        public String scenario15() throws InterruptedException {
            var id = UUID.randomUUID().toString();
            var req = HttpRequest.newBuilder(url.resolve("/15?" + id)).build();

            List<Callable<String>> reqs =
                    Collections.nCopies(5, () -> {
                        var resp = client.send(req, HttpResponse.BodyHandlers.ofString());
                        if (resp.statusCode() == 200) {
                            return resp.body();
                        } else {
                            throw new Exception("request failed");
                        }
                    });

            // the first failure interrupts the other requests, and par returns once they have all stopped
            try {
                par(reqs);
            } catch (JoxScopeExecutionException e) {
                // expected: one of the requests fails
            }

            var resultReq = HttpRequest.newBuilder(url.resolve("/15?result=" + id)).build();
            try {
                return client.send(resultReq, HttpResponse.BodyHandlers.ofString()).body();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }


        String scenario(int num) throws InterruptedException {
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

        List<String> results() throws InterruptedException {
            return List.of(scenario1(), scenario2(), scenario3(), scenario4(), scenario5(), scenario6(), scenario7(), scenario8(), scenario9(), scenario10(), scenario11(), scenario12(), scenario13(), scenario14(), scenario15());
        }
    }

    // With no arguments, runs all scenarios against http://localhost:8080
    // With a scenario number and a base URL, runs that scenario and prints its result
    void main(String[] args) throws URISyntaxException, InterruptedException {
        if (args.length == 2) {
            var scenarios = new Scenarios(new URI(args[1]));
            System.out.println(scenarios.scenario(Integer.parseInt(args[0])));
            System.exit(0);
        } else if (args.length == 0) {
            var scenarios = new Scenarios(new URI("http://localhost:8080"));
            scenarios.results().forEach(System.out::println);
        } else {
            System.err.println("usage: java-jox [<scenario 1-15> <base url>]");
            System.exit(2);
        }
    }

}

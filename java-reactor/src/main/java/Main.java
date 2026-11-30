import com.sun.management.OperatingSystemMXBean;

import java.lang.management.ManagementFactory;
import java.net.URI;
import java.net.URISyntaxException;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.util.List;
import java.util.Random;
import java.util.UUID;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;
import reactor.netty.Connection;
import reactor.netty.http.client.HttpClient;
import reactor.netty.resources.ConnectionProvider;
import reactor.util.function.Tuple2;
import reactor.util.retry.Retry;

// Note: Intentionally, code is not shared across scenarios
public class Main {

    static class Scenarios {
        private final URI url;
        private final HttpClient client;

        Scenarios(URI url) {
            this.url = url;
            this.client = HttpClient.create();
        }

        public String scenario1() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/1")
                    .responseContent()
                    .aggregate()
                    .asString();

            return Mono.firstWithValue(request.get(), request.get()).block();
        }

        public String scenario2() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/2")
                    .responseContent()
                    .aggregate()
                    .asString();

            return Mono.firstWithValue(request.get(), request.get()).block();
        }

        public String scenario3() {
            var provider = ConnectionProvider.builder("scenario3")
                    .maxConnections(10_000)
                    .pendingAcquireMaxCount(10_000)
                    .build();
            var scenario3Client = HttpClient.create(provider);

            Supplier<Mono<String>> request = () -> scenario3Client.get()
                    .uri(url + "/3")
                    .responseContent()
                    .aggregate()
                    .asString();

            var requests = IntStream.rangeClosed(1, 10_000)
                    .mapToObj(_ -> request.get())
                    .toList();

            return Mono.firstWithValue(requests).block();
        }

        public String scenario4() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/4")
                    .responseContent()
                    .aggregate()
                    .asString();

            var timedRequest = request.get().timeout(Duration.ofSeconds(1));
            var normalRequest = request.get();

            return Mono.firstWithValue(timedRequest, normalRequest).block();
        }

        public String scenario5() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/5")
                    .responseSingle((resp, bytes) -> {
                        if (resp.status().code() == 200) {
                            return bytes.asString();
                        } else {
                            return Mono.error(new RuntimeException("invalid response"));
                        }
                    });

            return Mono.firstWithValue(request.get(), request.get()).block();
        }

        public String scenario6() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/6")
                    .responseSingle((resp, bytes) -> {
                        if (resp.status().code() == 200) {
                            return bytes.asString();
                        } else {
                            return Mono.error(new RuntimeException("invalid response"));
                        }
                    });

            return Mono.firstWithValue(request.get(), request.get(), request.get()).block();
        }

        public String scenario7() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/7")
                    .responseContent()
                    .aggregate()
                    .asString();

            var delayedRequest = Mono.delay(Duration.ofSeconds(3)).then(request.get());

            return Mono.firstWithValue(request.get(), delayedRequest).block();
        }

        public String scenario8() {
            Supplier<Mono<String>> openReq = () -> client.get()
                    .uri(url + "/8?open")
                    .responseContent()
                    .aggregate()
                    .asString();

            Supplier<Mono<String>> requestWithResource = () -> Mono.usingWhen(
                    openReq.get(),
                    id -> client.get()
                            .uri(url + "/8?use=" + id)
                            .responseSingle((resp, bytes) -> {
                                if (resp.status().code() == 200) {
                                    return bytes.asString();
                                } else {
                                    return Mono.error(new RuntimeException("invalid response"));
                                }
                            }),
                    id -> client.get()
                            .uri(url + "/8?close=" + id)
                            .responseContent()
                            .aggregate()
                            .asString()
            );

            return Mono.firstWithValue(requestWithResource.get(), requestWithResource.get()).block();
        }

        public String scenario9() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/9")
                    .responseSingle((resp, bytes) -> {
                        if (resp.status().code() == 200) {
                            return bytes.asString();
                        } else {
                            return Mono.empty();
                        }
                    });

            var requests = IntStream.rangeClosed(1, 10)
                    .mapToObj(_ -> request.get())
                    .toList();

            return Flux.merge(requests)
                    .collect(Collectors.joining())
                    .block();
        }

        public String scenario10() {
            var id = UUID.randomUUID().toString();

            Mono<Void> cpuIntensiveTask = Mono.<Void>fromCallable(() -> {
                try {
                    var messageDigest = MessageDigest.getInstance("SHA-512");
                    var result = new byte[512];
                    new Random().nextBytes(result);
                    while (!Thread.interrupted()) {
                        result = messageDigest.digest(result);
                    }
                } catch (NoSuchAlgorithmException e) {
                    throw new RuntimeException(e);
                }
                return null;
            }).subscribeOn(Schedulers.boundedElastic());

            Mono<String> blockerRequest = client.get()
                    .uri(url + "/10?" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            // blocker: HTTP request races with CPU task - when HTTP completes, CPU is cancelled
            Mono<Void> blocker = Mono.firstWithSignal(blockerRequest.then(), cpuIntensiveTask);

            var osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean.class);

            Mono<String> loadPoller = Mono.defer(() -> {
                var load = osBean.getProcessCpuLoad() * osBean.getAvailableProcessors();
                return client.get()
                        .uri(url + "/10?" + id + "=" + load)
                        .responseSingle((resp, bytes) -> {
                            if (resp.status().code() >= 200 && resp.status().code() < 300) {
                                return bytes.asString();
                            } else if (resp.status().code() >= 300 && resp.status().code() < 400) {
                                return Mono.error(new RuntimeException("continue"));
                            } else {
                                return bytes.asString().flatMap(body -> Mono.error(new RuntimeException(body)));
                            }
                        });
            }).retryWhen(reactor.util.retry.Retry.fixedDelay(Long.MAX_VALUE, Duration.ofSeconds(1))
                    .filter(e -> e.getMessage().equals("continue")));

            // Run blocker and loadPoller in parallel, return loadPoller's result
            return Mono.zip(blocker.then(Mono.just("")), loadPoller)
                    .map(Tuple2::getT2)
                    .block();
        }

        public String scenario11() {
            Supplier<Mono<String>> request = () -> client.get()
                    .uri(url + "/11")
                    .responseContent()
                    .aggregate()
                    .asString();

            var innerRace = Mono.firstWithValue(request.get(), request.get());
            return Mono.firstWithValue(request.get(), innerRace).block();
        }

        public String scenario12() {
            var id = UUID.randomUUID().toString();

            // completes when the retrying racer's release response has arrived
            Sinks.Empty<Void> released = Sinks.empty();
            Supplier<Mono<Void>> release = () -> client.get()
                    .uri(url + "/12?release=" + id)
                    .responseContent()
                    .aggregate()
                    .asString()
                    .then()
                    .doOnSuccess(_ -> released.tryEmitEmpty())
                    .doOnError(released::tryEmitError);

            // one attempt: a 200 is the result; a 503 waits for its Retry-After (cancellable), then completes empty to retry
            Mono<String> attempt = client.get()
                    .uri(url + "/12?attempt=" + id)
                    .responseSingle((resp, bytes) -> {
                        var retryAfter = resp.responseHeaders().get("Retry-After");
                        if (resp.status().code() == 200) {
                            return bytes.asString();
                        } else if (resp.status().code() == 503 && retryAfter != null) {
                            return bytes.then(Mono.delay(Duration.ofSeconds(Long.parseLong(retryAfter)))).then(Mono.empty());
                        } else {
                            return Mono.error(new RuntimeException("invalid response"));
                        }
                    });

            // when this racer stops for any reason, including cancellation, its cleanup makes the release request
            Mono<String> retrying = Mono.usingWhen(
                    Mono.just(id),
                    _ -> attempt.repeatWhenEmpty(Integer.MAX_VALUE, emptys -> emptys),
                    _ -> release.get(),
                    (_, _) -> release.get(),
                    _ -> release.get()
            );

            Mono<String> plain = client.get()
                    .uri(url + "/12?" + id)
                    .responseSingle((resp, bytes) -> {
                        if (resp.status().code() == 200) {
                            return bytes.asString();
                        } else {
                            return Mono.error(new RuntimeException("invalid response"));
                        }
                    });

            Mono<String> after = client.get()
                    .uri(url + "/12?after=" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            // firstWithValue cancels the loser without waiting for its cleanup, so wait for the release response explicitly
            return Mono.firstWithValue(retrying, plain)
                    .then(released.asMono())
                    .then(after)
                    .block();
        }

        public String scenario13() {
            var id = UUID.randomUUID().toString();

            Mono<String> request = client.get()
                    .uri(url + "/13?" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            Mono<String> result = client.get()
                    .uri(url + "/13?result=" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            // flatMap's concurrency keeps at most 10 requests open, starting the next as soon as one completes
            return Flux.range(0, 200)
                    .flatMap(_ -> request, 10)
                    .then(result)
                    .block();
        }

        public String scenario14() {
            var id = UUID.randomUUID().toString();

            // one attempt for an item, which times out after 1 second
            // cancelling the request closes its connection, and the timed-out attempt only fails once the connection is closed,
            // so that the retry doesn't open an 11th request while the old one is still open
            Function<Integer, Mono<String>> attempt = item -> Mono.defer(() -> {
                var connection = new AtomicReference<Connection>();
                return client
                        .doOnRequest((_, conn) -> connection.set(conn))
                        .get()
                        .uri(url + "/14?" + id + "=" + item)
                        .responseSingle((resp, bytes) -> {
                            if (resp.status().code() == 200) {
                                return bytes.asString();
                            } else {
                                return Mono.error(new RuntimeException("invalid response"));
                            }
                        })
                        .timeout(Duration.ofSeconds(1), Mono.defer(() -> {
                            var conn = connection.get();
                            var closed = conn == null ? Mono.<Void>empty() : conn.onDispose();
                            return closed.then(Mono.error(new TimeoutException()));
                        }));
            });

            Mono<String> result = client.get()
                    .uri(url + "/14?result=" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            // at most 10 items in flight, each retried after a timeout until it gets a 200
            return Flux.range(0, 100)
                    .flatMap(item -> attempt.apply(item).retryWhen(Retry.indefinitely().filter(e -> e instanceof TimeoutException)), 10)
                    .then(result)
                    .block();
        }

        public String scenario15() {
            var id = UUID.randomUUID().toString();

            // each request has a signal that completes when it has stopped: right away when it completes or fails,
            // and when its connection is closed when it's cancelled
            record Request(Mono<String> response, Mono<Void> stopped) {}
            Supplier<Request> request = () -> {
                var connection = new AtomicReference<Connection>();
                Sinks.Empty<Void> stopped = Sinks.empty();
                Mono<String> response = client
                        .doOnRequest((_, conn) -> connection.set(conn))
                        .get()
                        .uri(url + "/15?" + id)
                        .responseSingle((resp, bytes) -> {
                            if (resp.status().code() == 200) {
                                return bytes.asString();
                            } else {
                                return Mono.error(new RuntimeException("request failed"));
                            }
                        })
                        .doFinally(signal -> {
                            var conn = connection.get();
                            if (signal == SignalType.CANCEL && conn != null) {
                                conn.onDispose().subscribe(null, stopped::tryEmitError, stopped::tryEmitEmpty);
                            } else {
                                stopped.tryEmitEmpty();
                            }
                        });
                return new Request(response, stopped.asMono());
            };

            var requests = IntStream.range(0, 5).mapToObj(_ -> request.get()).toList();

            Mono<String> result = client.get()
                    .uri(url + "/15?result=" + id)
                    .responseContent()
                    .aggregate()
                    .asString();

            // Mono.when fails as soon as one request fails, cancelling the others
            // Reactor doesn't wait for cancelled requests to stop, so wait for their connections to close before the result request
            return Mono.when(requests.stream().map(Request::response).toList())
                    .onErrorResume(_ -> Mono.empty())
                    .then(Mono.when(requests.stream().map(Request::stopped).toList()))
                    .then(result)
                    .block();
        }

        String scenario(int num) {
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

        List<String> results() {
            return List.of(scenario1(), scenario2(), scenario3(), scenario4(), scenario5(), scenario6(), scenario7(), scenario8(), scenario9(), scenario10(), scenario11(), scenario12(), scenario13(), scenario14(), scenario15());
        }
    }

    // With no arguments, runs all scenarios against http://localhost:8080
    // With a scenario number and a base URL, runs that scenario, prints its result, and exits
    void main(String[] args) throws URISyntaxException {
        if (args.length == 2) {
            var scenarios = new Scenarios(new URI(args[1]));
            System.out.println(scenarios.scenario(Integer.parseInt(args[0])));
            System.out.flush();
            // exit even if leftover tasks or connections remain
            System.exit(0);
        } else if (args.length == 0) {
            var scenarios = new Scenarios(new URI("http://localhost:8080"));
            scenarios.results().forEach(System.out::println);
        } else {
            System.err.println("usage: java-reactor [<scenario 1-15> <base url>]");
            System.exit(2);
        }
    }

}

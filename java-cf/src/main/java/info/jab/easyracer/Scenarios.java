package info.jab.easyracer;

import module java.base;
import module java.net.http;
import module java.management;

import com.sun.management.OperatingSystemMXBean;

import org.jspecify.annotations.NullMarked;
import org.jspecify.annotations.Nullable;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

@NullMarked
public class Scenarios implements AutoCloseable {

    private static final Logger logger = LoggerFactory.getLogger(Scenarios.class);

    //Virtual threads 
    private static final long CONNECT_TIMEOUT_SECONDS = 5;
    private static final ThreadFactory VIRTUAL_THREAD_FACTORY =
        Thread.ofVirtual().name("easyracer-vt-cf-", 0).factory();
    private final ExecutorService executorService = Executors.newThreadPerTaskExecutor(VIRTUAL_THREAD_FACTORY);

    //HTTP client
    private final URI url;
    private final HttpClient client;
    private final HttpResponse.BodyHandler<String> config = HttpResponse.BodyHandlers.ofString();

    public Scenarios(URI url) {
        this.url = url;
        // HTTP/2 multiplexes on few connections and is capped by SETTINGS_MAX_CONCURRENT_STREAMS; scenario 3 needs
        // ~10k requests active on the server at once or its handler never reaches the winning branch (see scenario-server).
        this.client = httpClient(executorService, CONNECT_TIMEOUT_SECONDS);
    }

    //Helper methods
    
    private CompletableFuture<HttpResponse<String>> sendAsync(HttpClient client, HttpRequest request) {
        return client.sendAsync(request, config);
    }

    private HttpClient httpClient(Executor executor, long connectTimeoutSeconds) {
        return HttpClient.newBuilder()
            .version(HttpClient.Version.HTTP_1_1)
            .connectTimeout(Duration.ofSeconds(connectTimeoutSeconds))
            .executor(executor)
            .build();
    }

    private void sleep(long seconds) {
        try {
            Thread.sleep(seconds * 1000);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
        }
    }

    private HttpRequest request(String path) {
        return HttpRequest.newBuilder(url.resolve(path)).build();
    }

    private static String bodyIfOk(HttpResponse<String> response) {
        if (response.statusCode() != 200) {
            throw new IllegalStateException("Unexpected status " + response.statusCode());
        }
        return response.body();
    }

    // A racer: completes with the body of a 200 response, fails otherwise
    private CompletableFuture<String> sendNonBlocking(HttpClient client, HttpRequest request) {
        return sendAsync(client, request)
            .thenApplyAsync(Scenarios::bodyIfOk, executorService);
    }

    private List<CompletableFuture<String>> getPromisesAsync(int n, HttpClient client, HttpRequest request) {
        return IntStream.rangeClosed(1, n)
            .mapToObj(_ -> sendNonBlocking(client, request))
            .toList();
    }

    // The first racer to succeed wins, and the race fails if all racers fail.
    // Once the race is decided (or cancelled), the other racers are cancelled.
    @SuppressWarnings("FutureReturnValueIgnored")
    private CompletableFuture<String> raceAsync(List<CompletableFuture<String>> promises) {
        CompletableFuture<String> winner = new CompletableFuture<>();
        if (promises.isEmpty()) {
            winner.completeExceptionally(new IllegalArgumentException("No racers"));
            return winner;
        }

        AtomicInteger remaining = new AtomicInteger(promises.size());

        for (CompletableFuture<String> promise : promises) {
            promise.whenComplete((value, throwable) -> {
                if (throwable == null) {
                    winner.complete(value);
                } else if (remaining.decrementAndGet() == 0) {
                    winner.completeExceptionally(throwable);
                }
            });
        }

        winner.whenComplete((_, _) -> promises.forEach(promise -> promise.cancel(true)));

        return winner;
    }

    private String race(List<CompletableFuture<String>> promises) {
        return raceAsync(promises).join();
    }

    //Scenarios

    String scenario1() {
        logger.info("Scenario 1");
        HttpRequest request = request("/1");

        return race(List.of(
                sendNonBlocking(client, request),
                sendNonBlocking(client, request)));
    }

    String scenario2() {
        logger.info("Scenario 2");
        HttpRequest request = request("/2");

        return race(List.of(
                sendNonBlocking(client, request),
                sendNonBlocking(client, request)));
    }

    String scenario3() {
        logger.info("Scenario 3");
        HttpRequest request = request("/3");

        // OSX issue detected when you open 10k http connections
        // https://www.tianxiangxiong.com/2024/07/08/virtual-threads.html
        // In OSX, it is possible to solve the scenario using a Dynamic Headroom approach.
        return race(getPromisesAsync(10_000, client, request));
    }

    String scenario4() {
        logger.info("Scenario 4");
        HttpRequest shortRequest = HttpRequest.newBuilder(url.resolve("/4"))
            .timeout(Duration.ofSeconds(1))
            .build();
        HttpRequest request = request("/4");

        return race(List.of(
                sendNonBlocking(client, shortRequest),
                sendNonBlocking(client, request)));
    }

    String scenario5() {
        logger.info("Scenario 5");
        HttpRequest request = request("/5");

        return race(List.of(
                sendNonBlocking(client, request),
                sendNonBlocking(client, request)));
    }

    String scenario6() {
        logger.info("Scenario 6");
        HttpRequest request = request("/6");

        return race(List.of(
                sendNonBlocking(client, request),
                sendNonBlocking(client, request),
                sendNonBlocking(client, request)));
    }

    String scenario7() {
        logger.info("Scenario 7");

        var timeoutSeconds = 3;
        HttpRequest request = request("/7");

        CompletableFuture<String> immediate = sendNonBlocking(client, request);

        CompletableFuture<String> delayed = CompletableFuture.runAsync(() -> sleep(timeoutSeconds), executorService)
                .thenCompose(_ -> sendNonBlocking(client, request));

        return race(List.of(immediate, delayed));
    }

    @SuppressWarnings("FutureReturnValueIgnored")
    String scenario8() {
        logger.info("Scenario 8");

        HttpRequest openRequest = request("/8?open");
        Function<String, HttpRequest> useRequest = id -> request("/8?use=" + id);
        Function<String, HttpRequest> closeRequest = id -> request("/8?close=" + id);

        // open, then use, then always close; the racer wins with the body of a 200 "use" response
        Supplier<CompletableFuture<String>> flowSupplier = () -> sendAsync(client, openRequest)
            .thenApplyAsync(Scenarios::bodyIfOk, executorService)
            .thenComposeAsync(resourceId -> sendNonBlocking(client, useRequest.apply(resourceId))
                .handleAsync((body, throwable) -> sendAsync(client, closeRequest.apply(resourceId))
                    .thenApply(_ -> {
                        if (throwable != null) {
                            throw new CompletionException(throwable);
                        }
                        return Objects.requireNonNull(body);
                    }), executorService)
                .thenCompose(Function.identity()), executorService);

        return race(List.of(flowSupplier.get(), flowSupplier.get()));
    }

    String scenario9() {
        logger.info("Scenario 9");

        HttpRequest request = request("/9");

        record TimedResponse(Instant instant, HttpResponse<String> response) { }

        var promises = IntStream.rangeClosed(1, 10)
                .mapToObj(_ -> sendAsync(client, request)
                        .thenApplyAsync(response -> new TimedResponse(Instant.now(), response), executorService))
                .toList();

        Comparator<TimedResponse> timeComparator = Comparator.comparing(TimedResponse::instant);

        return promises.stream()
                .map(CompletableFuture::join)
                .filter(r -> r.response.statusCode() == 200)
                .sorted(timeComparator)
                .map(timedResponse -> timedResponse.response.body())
                .reduce("", String::concat);
    }

    final class CpuTask {

        private final ExecutorService executor;
        private final AtomicBoolean cancelled = new AtomicBoolean(false);

        CpuTask(ExecutorService executor) {
            this.executor = executor;
        }

        CompletableFuture<Void> start() {
            return CompletableFuture.runAsync(() -> {
                try {
                    var digest = MessageDigest.getInstance("SHA-512");
                    var buf = new byte[512];
                    new Random().nextBytes(buf);

                    while (!cancelled.get()) {
                        buf = digest.digest(buf);
                    }
                } catch (NoSuchAlgorithmException e) {
                    throw new RuntimeException(e);
                }
            }, executor);
        }

        void stop() {
            cancelled.set(true);
        }
    }

    final class CpuLoadPoller {

        private final HttpClient client;
        private final HttpResponse.BodyHandler<String> config;
        private final Executor executor;

        CpuLoadPoller(HttpClient client,
                HttpResponse.BodyHandler<String> config,
                Executor executor) {
            this.client = client;
            this.config = config;
            this.executor = executor;
        }

        CompletableFuture<String> poll(OperatingSystemMXBean osBean, String id) {

            var load = osBean.getProcessCpuLoad() * osBean.getAvailableProcessors();
            HttpRequest request = Scenarios.this.request("/10?" + id + "=" + load);

            return client.sendAsync(request, config)
                    .thenComposeAsync(response -> {
                        int status = response.statusCode();

                        if (status >= 200 && status < 300) {
                            return CompletableFuture.completedFuture(response.body());
                        }

                        if (status >= 300 && status < 400) {
                            return CompletableFuture
                                    .runAsync(() -> sleep(1), executor)
                                    .thenCompose(_ -> poll(osBean, id));
                        }

                        return CompletableFuture.failedFuture(
                                new IllegalStateException("Unexpected status " + status + ": " + response.body()));
                    }, executor);
        }
    }

    String scenario10() {
        logger.info("Scenario 10");

        var id = UUID.randomUUID().toString();
        var osBean = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean.class);

        var cpuTask = new CpuTask(executorService);
        var poller = new CpuLoadPoller(client, config, executorService);

        CompletableFuture<Void> cpu = cpuTask.start();

        CompletableFuture<HttpResponse<String>> blocker = sendAsync(client, request("/10?" + id))
                .whenCompleteAsync((_, _) -> cpuTask.stop(), executorService);

        CompletableFuture<String> result = poller.poll(osBean, id);

        var value = result.join();

        blocker.join();
        cpu.join();

        return value;
    }

    String scenario11() {
        logger.info("Scenario 11");

        HttpRequest request = request("/11");

        // inner race of 2 requests
        CompletableFuture<String> inner = raceAsync(getPromisesAsync(2, client, request));

        // third request
        CompletableFuture<String> third = sendNonBlocking(client, request);

        return race(List.of(inner, third));
    }

    String scenario12() {
        logger.info("Scenario 12");

        var id = UUID.randomUUID().toString();
        HttpRequest attemptRequest = request("/12?attempt=" + id);
        HttpRequest releaseRequest = request("/12?release=" + id);
        HttpRequest plainRequest = request("/12?" + id);
        HttpRequest afterRequest = request("/12?after=" + id);

        // Racer 1: requests, and on a 503 waits Retry-After seconds and requests again.
        // Cancelling result() stops the racer: it cancels the in-flight request or retry wait.
        // released() completes with the response of the release request that the racer makes once it has stopped.
        final class RetryingRacer {

            private final CompletableFuture<String> result = new CompletableFuture<>();
            private final CompletableFuture<HttpResponse<String>> released;
            private @Nullable CompletableFuture<?> inFlight;

            RetryingRacer() {
                // the racer's "finally": once it stops for any reason, it makes the release request
                this.released = result
                        .handle((_, _) -> {
                            stopInFlight();
                            return releaseRequest;
                        })
                        .thenCompose(release -> client.sendAsync(release, HttpResponse.BodyHandlers.ofString()));
            }

            @SuppressWarnings("FutureReturnValueIgnored")
            CompletableFuture<String> start() {
                attempt().whenComplete((value, throwable) -> {
                    if (throwable == null) {
                        result.complete(value);
                    } else {
                        result.completeExceptionally(throwable);
                    }
                });
                return result;
            }

            CompletableFuture<HttpResponse<String>> released() {
                return released;
            }

            // runs the stage unless the racer has already stopped, in which case it's cancelled
            private synchronized <T> CompletableFuture<T> track(CompletableFuture<T> stage) {
                if (result.isDone()) {
                    stage.cancel(true);
                } else {
                    inFlight = stage;
                }
                return stage;
            }

            private synchronized void stopInFlight() {
                if (inFlight != null) {
                    // cancelling the sendAsync future itself closes the request's connection
                    inFlight.cancel(true);
                    inFlight = null;
                }
            }

            private CompletableFuture<String> attempt() {
                return track(client.sendAsync(attemptRequest, HttpResponse.BodyHandlers.ofString()))
                        .thenCompose(response -> {
                            var retryAfter = response.headers().firstValue("Retry-After");
                            if (response.statusCode() == 200) {
                                return CompletableFuture.completedFuture(response.body());
                            }
                            if (response.statusCode() == 503 && retryAfter.isPresent()) {
                                // a wait that ends early, and never retries, when it's cancelled
                                var wait = new CompletableFuture<@Nullable Void>()
                                        .completeOnTimeout(null, Long.parseLong(retryAfter.get()), TimeUnit.SECONDS);
                                return track(wait).thenCompose(_ -> attempt());
                            }
                            return CompletableFuture.failedFuture(
                                    new IllegalStateException("Unexpected status " + response.statusCode()));
                        });
            }
        }

        var retrying = new RetryingRacer();
        CompletableFuture<String> racer1 = retrying.start();

        // Racer 2: a plain request; the sendAsync future is kept so the race can cancel it
        CompletableFuture<HttpResponse<String>> plainSend = client.sendAsync(plainRequest, HttpResponse.BodyHandlers.ofString());
        CompletableFuture<String> racer2 = plainSend.thenApply(response -> {
            if (response.statusCode() != 200) {
                throw new IllegalStateException("Unexpected status " + response.statusCode());
            }
            return response.body();
        });

        // the first racer to succeed wins; once the race is decided, both racers are cancelled
        var winner = new CompletableFuture<String>();
        var remaining = new AtomicInteger(2);
        BiConsumer<String, Throwable> onRacerDone = (value, throwable) -> {
            if (throwable == null) {
                winner.complete(value);
            } else if (remaining.decrementAndGet() == 0) {
                winner.completeExceptionally(throwable);
            }
        };
        racer1.whenComplete(onRacerDone);
        racer2.whenComplete(onRacerDone);

        // the race is over once the loser has stopped and its release response arrived
        return winner
                .whenComplete((_, _) -> {
                    racer1.cancel(true);
                    plainSend.cancel(true);
                })
                .handle((_, _) -> null)
                .thenCompose(_ -> retrying.released())
                .thenCompose(_ -> client.sendAsync(afterRequest, HttpResponse.BodyHandlers.ofString()))
                .thenApply(HttpResponse::body)
                .join();
    }

    String scenario13() {
        logger.info("Scenario 13");

        var id = UUID.randomUUID().toString();
        HttpRequest request = request("/13?" + id);
        HttpRequest resultRequest = request("/13?result=" + id);

        // 10 chains of requests: each chain opens its next request as soon as its previous one completes,
        // so at most 10 are open at a time until the 200 requests run out
        var remaining = new AtomicInteger(200);

        final class Chain {
            CompletableFuture<Void> next() {
                if (remaining.getAndDecrement() <= 0) {
                    return CompletableFuture.completedFuture(null);
                }
                return client.sendAsync(request, HttpResponse.BodyHandlers.ofString())
                        .thenCompose(response -> {
                            if (response.statusCode() != 200) {
                                return CompletableFuture.failedFuture(
                                        new IllegalStateException("Unexpected status " + response.statusCode()));
                            }
                            return next();
                        });
            }
        }

        var chains = IntStream.range(0, 10)
                .mapToObj(_ -> new Chain().next())
                .toArray(CompletableFuture<?>[]::new);

        return CompletableFuture.allOf(chains)
                .thenCompose(_ -> client.sendAsync(resultRequest, HttpResponse.BodyHandlers.ofString()))
                .thenApply(HttpResponse::body)
                .join();
    }

    String scenario14() {
        logger.info("Scenario 14");

        var id = UUID.randomUUID().toString();
        HttpRequest resultRequest = request("/14?result=" + id);

        // 10 chains take items from the queue: each chain requests its item, and on a timeout requests it again,
        // then moves on to the next item, so at most 10 requests are open at a time
        var items = new ConcurrentLinkedQueue<Integer>(IntStream.range(0, 100).boxed().toList());

        final class Chain {
            CompletableFuture<Void> next() {
                var item = items.poll();
                if (item == null) {
                    return CompletableFuture.completedFuture(null);
                }
                return fetch(item).thenCompose(_ -> next());
            }

            @SuppressWarnings("FutureReturnValueIgnored")
            private CompletableFuture<Void> fetch(int item) {
                HttpRequest request = request("/14?" + id + "=" + item);
                var send = client.sendAsync(request, HttpResponse.BodyHandlers.ofString());

                // orTimeout would only stop waiting, so on the timeout cancel the sendAsync future itself,
                // which closes the request's connection
                var timeout = new CompletableFuture<@Nullable Void>().completeOnTimeout(null, 1, TimeUnit.SECONDS);
                timeout.thenRun(() -> send.cancel(true));
                send.whenComplete((_, _) -> timeout.cancel(false));

                return send.handle((response, throwable) -> {
                    if (throwable == null && response.statusCode() == 200) {
                        return CompletableFuture.<Void>completedFuture(null);
                    }
                    if (throwable != null && timeout.isDone() && !timeout.isCancelled()) {
                        // timed out and cancelled: request the item again
                        return fetch(item);
                    }
                    return CompletableFuture.<Void>failedFuture(throwable != null
                            ? throwable
                            : new IllegalStateException("Unexpected status " + response.statusCode()));
                }).thenCompose(Function.identity());
            }
        }

        var chains = IntStream.range(0, 10)
                .mapToObj(_ -> new Chain().next())
                .toArray(CompletableFuture<?>[]::new);

        return CompletableFuture.allOf(chains)
                .thenCompose(_ -> client.sendAsync(resultRequest, HttpResponse.BodyHandlers.ofString()))
                .thenApply(HttpResponse::body)
                .join();
    }

    String scenario15() {
        logger.info("Scenario 15");

        var id = UUID.randomUUID().toString();
        HttpRequest request = request("/15?" + id);
        HttpRequest resultRequest = request("/15?result=" + id);

        // 5 requests that must all succeed; the sendAsync futures are kept so a failure can cancel them
        List<CompletableFuture<HttpResponse<String>>> sends = IntStream.range(0, 5)
                .mapToObj(_ -> client.sendAsync(request, HttpResponse.BodyHandlers.ofString()))
                .toList();

        // fail-fast "all": completes when all succeed, or fails on the first failure
        var all = new CompletableFuture<@Nullable Void>();
        for (var send : sends) {
            send.whenComplete((response, throwable) -> {
                if (throwable != null) {
                    all.completeExceptionally(throwable);
                } else if (response.statusCode() != 200) {
                    all.completeExceptionally(new IllegalStateException("Unexpected status " + response.statusCode()));
                }
            });
        }
        CompletableFuture.allOf(sends.toArray(CompletableFuture<?>[]::new)).thenRun(() -> all.complete(null));

        // the failure cancels the other requests; the result request is made after all of them have stopped
        return all
                .whenComplete((_, throwable) -> {
                    if (throwable != null) {
                        sends.forEach(send -> send.cancel(true));
                    }
                })
                .handle((_, _) -> null)
                .thenCompose(_ -> CompletableFuture.allOf(sends.toArray(CompletableFuture<?>[]::new)).handle((_, _) -> null))
                .thenCompose(_ -> client.sendAsync(resultRequest, HttpResponse.BodyHandlers.ofString()))
                .thenApply(HttpResponse::body)
                .join();
    }

    String scenario(int number) {
        return switch (number) {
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
            default -> throw new IllegalArgumentException("Unknown scenario: " + number);
        };
    }

    @Override
    public void close() {
        executorService.shutdown();
        try {
            executorService.awaitTermination(10, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
            throw new RuntimeException(e);
        } finally {
            executorService.shutdownNow();
        }
    }
}

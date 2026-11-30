package info.jab.easyracer;

import module java.base;
import module java.net.http;
import module java.management;

import org.jspecify.annotations.NullMarked;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import io.reactivex.rxjava4.core.Completable;
import io.reactivex.rxjava4.core.Maybe;
import io.reactivex.rxjava4.core.Observable;
import io.reactivex.rxjava4.core.Scheduler;
import io.reactivex.rxjava4.core.Single;
import io.reactivex.rxjava4.disposables.CompositeDisposable;
import io.reactivex.rxjava4.disposables.Disposable;
import io.reactivex.rxjava4.schedulers.Schedulers;
import io.reactivex.rxjava4.subjects.SingleSubject;

@NullMarked
public class Scenarios implements AutoCloseable {

    private static final Logger logger = LoggerFactory.getLogger(Scenarios.class);

    private static final HttpResponse.BodyHandler<String> BODY_HANDLER = HttpResponse.BodyHandlers.ofString();

    private static final ThreadFactory VIRTUAL_THREAD_FACTORY =
        Thread.ofVirtual().name("easyracer-vt-", 0).factory();

    private final URI url;
    private final ExecutorService executor;
    private final Scheduler scheduler;
    private final HttpClient client;

    public Scenarios(URI url) {
        this.url = url;
        this.executor = Executors.newThreadPerTaskExecutor(VIRTUAL_THREAD_FACTORY);
        this.scheduler = Schedulers.from(executor);
        this.client = HttpClient.newBuilder()
            .version(HttpClient.Version.HTTP_1_1)
            .connectTimeout(Duration.ofSeconds(5))
            // Drives async HTTP completion and dependent CF stages; avoids default FJP for many parallel requests.
            .executor(executor)
            .build();
    }

    //Helper methods

    private Single<String> request(String path) {
        var httpRequest = HttpRequest.newBuilder(url.resolve(path))
            .GET()
            .build();
        return bodyOf200(exchange(httpRequest));
    }

    private Single<String> request(String path, Duration timeout) {
        var httpRequest = HttpRequest.newBuilder(url.resolve(path))
            .timeout(timeout)
            .GET()
            .build();
        return bodyOf200(exchange(httpRequest));
    }

    /** Emits the body of a 200 response; any other status code is an error, so the request loses a race. */
    private static Single<String> bodyOf200(Single<HttpResponse<String>> response) {
        return response.flatMap(r -> r.statusCode() == 200
            ? Single.just(r.body())
            : Single.error(new IllegalStateException("invalid response: " + r.statusCode())));
    }

    /**
     * Sends the request asynchronously; emits the full response (any status code) or fails on transport error.
     */
    private Single<HttpResponse<String>> exchange(HttpRequest request) {
        return Single.defer(() -> {
            CompletableFuture<HttpResponse<String>> future =
                client.sendAsync(request, BODY_HANDLER);

            return Single.fromCompletionStage(future)
                .doOnDispose(() -> future.cancel(true));
        }).onErrorResumeNext(error -> Single.error(
            error instanceof CompletionException ce && ce.getCause() != null
                ? ce.getCause()
                : error));
    }

    /**
     * The first request to succeed wins and the others are disposed; a failed request (error or non-200 response) loses.
     * Fails only if every request fails.
     */
    @SafeVarargs
    @SuppressWarnings({"unchecked", "varargs"})
    private static Single<String> race(Single<String>... requests) {
        return Observable.mergeArrayDelayError(
                Arrays.stream(requests)
                    .map(Single::toObservable)
                    .toArray(Observable[]::new))
            .firstOrError();
    }

    //Scenarios
    
    public Single<String> scenario1() {
        logger.info("Scenario 1");
        Supplier<Single<String>> req = () -> request("/1");

        return race(
            req.get(), 
            req.get());
    }

    public Single<String> scenario2() {
        logger.info("Scenario 2");
        Supplier<Single<String>> req = () -> request("/2");

        return race(
            req.get(), 
            req.get());
    }

    @SuppressWarnings("unchecked")
    public Single<String> scenario3() {
        logger.info("Scenario 3");
        Supplier<Single<String>> req = () -> request("/3");

        Single<String>[] requests = IntStream.range(0, 10_000)
            .mapToObj(_ -> req.get())
            .toArray(Single[]::new);

        return race(requests);
    }

    public Single<String> scenario4() {
        logger.info("Scenario 4");
        var shortRequest = request("/4", Duration.ofSeconds(1));
        var normalRequest = request("/4");

        return race(
            shortRequest, 
            normalRequest);
    }

    public Single<String> scenario5() {
        logger.info("Scenario 5");
        Supplier<Single<String>> req = () -> request("/5");

        return race(
            req.get(), 
            req.get());
    }

    public Single<String> scenario6() {
        logger.info("Scenario 6");
        Supplier<Single<String>> req = () -> request("/6");
        
        return race(
            req.get(), 
            req.get(), 
            req.get());
    }

    public Single<String> scenario7() {
        logger.info("Scenario 7");
        var hedgeDelaySeconds = 3;
        Single<String> immediate = request("/7");
        Single<String> hedge = Single.timer(hedgeDelaySeconds, TimeUnit.SECONDS, scheduler)
            .flatMap(__ -> request("/7"));
        // Hedge request often never completes HTTP; first successful response wins — typically immediate.
        return Single.ambArray(
                immediate.onErrorResumeWith(Single.never()),
                hedge.onErrorResumeWith(Single.never()));
    }

    public Single<String> scenario8() {
        logger.info("Scenario 8");

        Supplier<Single<String>> resourceFlow = () -> {
            return request("/8?open").flatMap(openBody -> {
                var resourceId = openBody.trim();
                var close = exchange(HttpRequest.newBuilder(url.resolve("/8?close=" + resourceId)).GET().build());
                // the resource is closed whether "use" succeeded or not; a non-200 "use" loses the race
                return exchange(HttpRequest.newBuilder(url.resolve("/8?use=" + resourceId)).GET().build())
                    .flatMap(useResponse -> close.flatMap(__ -> bodyOf200(Single.just(useResponse))));
            });
        };

        return race(
            resourceFlow.get(), 
            resourceFlow.get());
    }

    public Single<String> scenario9() {
        logger.info("Scenario 9");

        record TimedResponse(Instant instant, HttpResponse<String> response) {}

        var httpRequest = HttpRequest.newBuilder(url.resolve("/9")).GET().build();
        List<Single<TimedResponse>> requests = IntStream.rangeClosed(1, 10)
            .mapToObj(index -> exchange(httpRequest).map(response -> new TimedResponse(Instant.now(), response)))
            .toList();
        Comparator<TimedResponse> byCompletionTime = Comparator.comparing(TimedResponse::instant);
        return Observable.fromIterable(requests)
            .flatMapSingle(responseSingle -> responseSingle)
            .toList()
            .map(completed ->
                completed.stream()
                    .filter(entry -> entry.response.statusCode() == 200)
                    .sorted(byCompletionTime)
                    .map(entry -> entry.response.body())
                    .reduce("", String::concat));
    }

    public Single<String> scenario10() {
        logger.info("Scenario 10");
        var id = UUID.randomUUID().toString();
        var availableProcessors = Runtime.getRuntime().availableProcessors();

        // CPU-burning task: hashes a buffer until the surrounding subscription is disposed.
        Completable cpuTask = Completable.create(emitter -> {
            logger.info("scenario10 cpuTask");
            var digest = MessageDigest.getInstance("SHA-512");
            var buf = new byte[512];
            new Random().nextBytes(buf);
            while (!emitter.isDisposed()) {
                buf = digest.digest(buf);
            }
            emitter.onComplete();
        }).subscribeOn(scheduler);

        // Server-held request that signals "test in progress"; resolves when the server is satisfied.
        Completable blocker = exchange(HttpRequest.newBuilder(url.resolve("/10?" + id)).GET().build())
            .observeOn(scheduler)
            .doOnSuccess(__ -> logger.info("scenario10 blocker"))
            .ignoreElement();

        // Reports the measured CPU load once per second, retrying on 3xx until success or terminal status.
        Single<String> loader = Single
            .defer(() -> {
                double load = processCpuLoadFraction() * availableProcessors;
                return exchange(HttpRequest.newBuilder(url.resolve("/10?" + id + "=" + load)).GET().build());
            })
            .observeOn(scheduler)
            .flatMapMaybe(response -> {
                int status = response.statusCode();
                if (status >= 200 && status < 300) {
                    return Maybe.just(response.body());
                }
                if (status >= 300 && status < 400) {
                    // empty -> repeatWhen schedules another poll after the delay
                    return Maybe.empty();
                }
                return Maybe.error(new IllegalStateException("invalid response: " + status + " " + response.body()));
            })
            .toObservable()
            .repeatWhen(completions -> completions.delay(1, TimeUnit.SECONDS, scheduler))
            .firstOrError()
            .doOnSubscribe(__ -> logger.info("scenario10 loader"))
            .subscribeOn(scheduler);

        // Start CPU loop and blocker concurrently; the blocker's completion stops the CPU loop so the loader can observe the drop.
        return Single.using(
            () -> {
                Disposable cpu = cpuTask.subscribe(
                    () -> {},
                    error -> logger.warn("scenario10 cpuTask error", error));
                Disposable blockerSub = blocker.subscribe(
                    cpu::dispose,
                    error -> {
                        logger.warn("scenario10 blocker error", error);
                        cpu.dispose();
                    });
                return new CompositeDisposable(cpu, blockerSub);
            },
            __ -> loader,
            Disposable::dispose);
    }

    /** JVM process CPU usage in {@code [0, 1]} from {@code java.lang:type=OperatingSystem}, or {@code 0} if absent. */
    private static double processCpuLoadFraction() {
        try {
            var mbeanServer = ManagementFactory.getPlatformMBeanServer();
            var objectName = ObjectName.getInstance("java.lang:type=OperatingSystem");
            var value = mbeanServer.getAttribute(objectName, "ProcessCpuLoad");
            if (value instanceof Double d && !d.isNaN() && d >= 0) {
                return d;
            }
        } catch (JMException | ClassCastException e) {
            logger.debug("ProcessCpuLoad not available: {}", e.toString());
        }
        return 0.0;
    }

    public Single<String> scenario11() {
        logger.info("Scenario 11");
        var httpRequest = HttpRequest.newBuilder(url.resolve("/11")).GET().build();
        
        Supplier<Single<String>> req = () -> bodyOf200(exchange(httpRequest));
        Single<String> innerRace = race(req.get(), req.get());
        return race(req.get(), innerRace);
    }

    public Single<String> scenario12() {
        logger.info("Scenario 12");
        var id = UUID.randomUUID().toString();

        // sends a request; disposing the subscription cancels the request, which closes its connection
        Function<String, Single<HttpResponse<String>>> send = path -> Single.defer(() -> {
            var future = client.sendAsync(HttpRequest.newBuilder(url.resolve(path)).build(),
                HttpResponse.BodyHandlers.ofString());
            return Single.fromCompletionStage(future)
                .doOnDispose(() -> future.cancel(true));
        });

        // the release response: racer 1 has stopped when it emits
        SingleSubject<String> released = SingleSubject.create();

        // each attempt either emits the body of a 200, or waits Retry-After (the timer is disposed if the racer loses)
        // and completes, so that repeat() makes the next attempt
        Observable<String> retrying = send.apply("/12?attempt=" + id)
            .flatMapObservable(response -> {
                var retryAfter = response.headers().firstValue("Retry-After");
                if (response.statusCode() == 200) {
                    return Observable.just(response.body());
                } else if (response.statusCode() == 503 && retryAfter.isPresent()) {
                    return Observable.timer(Long.parseLong(retryAfter.get()), TimeUnit.SECONDS, scheduler)
                        .ignoreElements()
                        .<String>toObservable();
                } else {
                    return Observable.error(new IllegalStateException("invalid response: " + response.statusCode()));
                }
            })
            .repeat()
            .take(1)
            // runs when the racer stops for any reason, including disposal; the release request is its own
            // subscription, so it isn't disposed with the racer
            .doFinally(() -> send.apply("/12?release=" + id).map(HttpResponse::body).subscribe(released));

        Observable<String> plain = send.apply("/12?" + id)
            .flatMapObservable(response -> response.statusCode() == 200
                ? Observable.just(response.body())
                : Observable.error(new IllegalStateException("invalid response: " + response.statusCode())));

        // firstOrError disposes the loser when the winner emits; the winner's body is discarded,
        // and the after request waits for the loser's release response
        return Observable.mergeArrayDelayError(retrying, plain)
            .firstOrError()
            .flatMap(_ -> released)
            .flatMap(_ -> send.apply("/12?after=" + id))
            .map(HttpResponse::body);
    }

    public Single<String> scenario13() {
        logger.info("Scenario 13");
        var id = UUID.randomUUID().toString();

        Function<String, Single<HttpResponse<String>>> send = path -> Single.defer(() -> {
            var future = client.sendAsync(HttpRequest.newBuilder(url.resolve(path)).build(),
                HttpResponse.BodyHandlers.ofString());
            return Single.fromCompletionStage(future)
                .doOnDispose(() -> future.cancel(true));
        });

        Observable<String> request = send.apply("/13?" + id)
            .flatMapObservable(response -> response.statusCode() == 200
                ? Observable.just(response.body())
                : Observable.error(new IllegalStateException("invalid response: " + response.statusCode())));

        // at most 10 requests subscribed at a time; the next one starts as soon as one completes
        return Observable.range(0, 200)
            .flatMap(_ -> request, 10)
            .ignoreElements()
            .andThen(Single.defer(() -> send.apply("/13?result=" + id)))
            .map(HttpResponse::body);
    }

    public Single<String> scenario14() {
        logger.info("Scenario 14");
        var id = UUID.randomUUID().toString();

        // disposing the subscription (which timeout does) cancels the request, which closes its connection
        Function<String, Single<HttpResponse<String>>> send = path -> Single.defer(() -> {
            var future = client.sendAsync(HttpRequest.newBuilder(url.resolve(path)).build(),
                HttpResponse.BodyHandlers.ofString());
            return Single.fromCompletionStage(future)
                .doOnDispose(() -> future.cancel(true));
        });

        // a timed-out request is cancelled and the item is requested again, in the same one of the 10 slots
        Function<Integer, Observable<String>> requestItem = item -> send.apply("/14?" + id + "=" + item)
            .timeout(1, TimeUnit.SECONDS, scheduler)
            .retry(error -> error instanceof TimeoutException)
            .flatMapObservable(response -> response.statusCode() == 200
                ? Observable.just(response.body())
                : Observable.error(new IllegalStateException("invalid response: " + response.statusCode())));

        return Observable.range(0, 100)
            .flatMap(requestItem::apply, 10)
            .ignoreElements()
            .andThen(Single.defer(() -> send.apply("/14?result=" + id)))
            .map(HttpResponse::body);
    }

    public Single<String> scenario15() {
        logger.info("Scenario 15");
        var id = UUID.randomUUID().toString();

        // disposing the subscription cancels the request, which closes its connection
        Function<String, Single<HttpResponse<String>>> send = path -> Single.defer(() -> {
            var future = client.sendAsync(HttpRequest.newBuilder(url.resolve(path)).build(),
                HttpResponse.BodyHandlers.ofString());
            return Single.fromCompletionStage(future)
                .doOnDispose(() -> future.cancel(true));
        });

        Observable<String> request = send.apply("/15?" + id)
            .flatMapObservable(response -> response.statusCode() == 200
                ? Observable.just(response.body())
                : Observable.error(new IllegalStateException("invalid response: " + response.statusCode())));

        // merge is fail-fast: the first error disposes (cancels) the other requests before it's passed on,
        // so the result request is only sent after they're cancelled
        return Observable.range(0, 5)
            .flatMap(_ -> request)
            .ignoreElements()
            .onErrorComplete()
            .andThen(Single.defer(() -> send.apply("/15?result=" + id)))
            .map(HttpResponse::body);
    }

    @Override
    public void close() {
        try {
            client.close();
        } finally {
            shutdownExecutor(executor);
        }
    }

    private static void shutdownExecutor(ExecutorService executor) {
        executor.shutdown();
        try {
            if (!executor.awaitTermination(30, TimeUnit.SECONDS)) {
                executor.shutdownNow();
            }
        } catch (InterruptedException e) {
            executor.shutdownNow();
            Thread.currentThread().interrupt();
        }
    }
}

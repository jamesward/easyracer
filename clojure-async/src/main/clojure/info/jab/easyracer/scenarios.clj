(ns info.jab.easyracer.scenarios
  "EasyRacer client implementation using babashka.http-client + core.async.

  See https://github.com/jamesward/easyracer for the scenario specs.

  Each scenario function takes a base URL string and returns the
  scenario's result: the winning response body, or nil if no racer won."
  (:require
    [babashka.http-client :as client]
    [clojure.core.async :as async]
    [clojure.string :as str])
  (:import
    (java.net URI)
    (java.net.http HttpClient HttpRequest HttpResponse HttpResponse$BodyHandlers)
    (java.security MessageDigest)
    (java.time Instant)
    (java.util Random)
    (java.util.concurrent CompletableFuture Executor Executors TimeUnit)
    (java.util.function BiConsumer)
    (org.slf4j Logger LoggerFactory))
  (:gen-class))

(def ^Logger logger
  (LoggerFactory/getLogger "info.jab.easyracer.Scenarios"))

;; ---------------------------------------------------------------------------
;; HTTP client utilities
;; ---------------------------------------------------------------------------

(def ^:private virtual-executor
  "Virtual-thread executor shared by HTTP async calls and CPU-heavy tasks."
  (delay
    (Executors/newThreadPerTaskExecutor
      (-> (Thread/ofVirtual)
          (.name "easyracer-vt-" 0)
          .factory))))

(def ^:private http-client
  "Single shared HTTP client (JDK HttpClient under the hood)."
  (delay
    (client/client
      {:version :http2
       :executor @virtual-executor
       :connect-timeout 10000})))

(defn executor
  "Expose the shared executor for delayed/nested CompletableFuture work."
  []
  @virtual-executor)

(defn http-ok?
  "Check if a response indicates success (200)."
  [{:keys [status]}]
  (= 200 status))

(defn response->verdict
  "Convert an HTTP response map to its body if it won, or ::lose."
  [resp]
  (if (http-ok? resp) (:body resp) ::lose))

(defn get-sync
  "Synchronous HTTP GET with consistent exception handling."
  ([url] (get-sync url {}))
  ([url opts]
   (try
     (client/get url
       (merge {:client @http-client
               :throw false}
              opts))
     (catch Exception e
       {:status 500 :body "" :error e}))))

(defn get-async
  "Asynchronous HTTP GET returning CompletableFuture<response-map>."
  ([url] (get-async url {}))
  ([url opts]
   (client/get url
     (merge {:async true
             :client @http-client
             :throw false}
            opts))))

(defn- cf->chan
  "Adapt CompletableFuture<response-map> to channel producing a winning body or ::lose."
  [^CompletableFuture cf]
  (let [c (async/chan 1)]
    (.whenComplete cf
      (reify BiConsumer
        (accept [_ result ex]
          (.info logger "Async response handler completed")
          (let [v (cond
                    ex     ::lose
                    result (response->verdict result)
                    :else  ::lose)]
            (async/put! c v)
            (async/close! c)))))
    c))

(defn race-futures
  "Race CompletableFutures and return the first 200 response's body, else nil.
   Pending futures are cancelled to force connection cleanup."
  [futures]
  (let [futures (vec futures)
        chans   (mapv cf->chan futures)
        winner  (async/<!!
                  (async/go-loop [pending (vec (map vector futures chans))]
                    (if (empty? pending)
                      nil
                      (let [pending-chans (mapv second pending)
                            [v ch] (async/alts! pending-chans)]
                        (if (string? v)
                          v
                          (recur (filterv #(not= (second %) ch) pending)))))))]
    (doseq [^CompletableFuture cf futures]
      (when-not (.isDone cf)
        (.cancel cf true)))
    winner))

(defn run-on-vt
  "Run function `f` on the shared virtual-thread executor."
  [f]
  (.execute ^Executor @virtual-executor f))

(defn- log-and-pass
  "Return a Java Function that logs a message and passes through input."
  [message]
  (reify java.util.function.Function
    (apply [_ x]
      (.info logger message)
      x)))

;; ---------------------------------------------------------------------------
;; Scenarios
;; ---------------------------------------------------------------------------

(defn scenario-1
  "Race two concurrent requests; the winner returns 'right'."
  [base-url]
  (.info logger "Scenario 1")
  (race-futures
    [(get-async (str base-url "/1"))
     (get-async (str base-url "/1"))]))

(defn scenario-2
  "Race two requests; one of them errors out."
  [base-url]
  (.info logger "Scenario 2")
  (race-futures
    [(get-async (str base-url "/2"))
     (get-async (str base-url "/2"))]))

(defn scenario-3
  "Race 10 000 concurrent requests."
  [base-url]
  (.info logger "Scenario 3")
  (let [url (str base-url "/3")
        futures (mapv (fn [_] (get-async url {:timeout 120000}))
                      (range 10000))]
    (race-futures futures)))

(defn scenario-4
  "Race two requests; one of them must time out after 1s. The short
   request is given a 1s :timeout so the underlying connection is
   actually closed when it expires."
  [base-url]
  (.info logger "Scenario 4")
  (race-futures
    [(get-async (str base-url "/4") {:timeout 1000})
     (get-async (str base-url "/4"))]))

(defn scenario-5
  "Race two requests; non-200 is a loser."
  [base-url]
  (.info logger "Scenario 5")
  (race-futures
    [(get-async (str base-url "/5"))
     (get-async (str base-url "/5"))]))

(defn scenario-6
  "Race three requests; non-200 is a loser."
  [base-url]
  (.info logger "Scenario 6")
  (race-futures
    [(get-async (str base-url "/6"))
     (get-async (str base-url "/6"))
     (get-async (str base-url "/6"))]))

(defn scenario-7
  "Hedging: start a request, wait at least 3 s, then start a second one."
  [base-url]
  (.info logger "Scenario 7")
  (let [url (str base-url "/7")
        first-cf  (-> (get-async url)
                      (.thenApply
                        (reify java.util.function.Function
                          (apply [_ resp]
                            (.info logger "Scenario 7: primary request completed")
                            resp))))
        ;; Build a CompletableFuture that fires the second call
        ;; after a 3-second delay using the JDK delayedExecutor.
        delayed-exec (CompletableFuture/delayedExecutor
                       3 TimeUnit/SECONDS (executor))
        second-cf (-> (CompletableFuture/supplyAsync
                        ^java.util.function.Supplier
                        (reify java.util.function.Supplier
                          (get [_] (get-async url)))
                        delayed-exec)
                      (.thenCompose
                        (reify java.util.function.Function
                          (apply [_ cf] cf)))
                      (.thenApply
                        (reify java.util.function.Function
                          (apply [_ resp]
                            (.info logger "Scenario 7: hedged request completed")
                            resp))))]
    (race-futures [first-cf second-cf])))

(defn scenario-8
  "Resource management: open -> use -> close. Race two such flows."
  [base-url]
  (.info logger "Scenario 8")
  (letfn [(resource-flow []
            (let [open-cf (get-async (str base-url "/8?open"))]
              (-> open-cf
                  (.thenCompose
                    (reify java.util.function.Function
                      (apply [_ open-resp]
                        (let [resource-id (:body open-resp)
                              use-cf  (get-async (str base-url "/8?use=" resource-id))
                              ;; Always close, regardless of use outcome.
                              close!  (fn [_]
                                        (get-async (str base-url "/8?close=" resource-id)))]
                          (.info logger (str "Scenario 8: opened resource id=" resource-id))
                          (-> use-cf
                              (.whenComplete
                                (reify BiConsumer
                                  (accept [_ _r _ex]
                                    (.info logger (str "Scenario 8: closing resource id=" resource-id))
                                    (close! resource-id)))))))))))) ]
    (race-futures [(resource-flow) (resource-flow)])))

(defn scenario-9
  "Make 10 concurrent requests; some return 200 with part of the answer.
   Concatenated in response-arrival order they form the answer."
  [base-url]
  (.info logger "Scenario 9")
  (let [url (str base-url "/9")
        cfs (mapv (fn [idx]
                    (-> (get-async url)
                        (.thenApply (log-and-pass (str "scenario9 promise" (inc idx))))
                        (.thenApply
                          (reify java.util.function.Function
                            (apply [_ resp]
                              {:at   (Instant/now)
                               :resp resp})))))
                  (range 10))
        ;; Wait for all to complete.
        results (->> cfs
                     (mapv #(.join ^CompletableFuture %))
                     (filter #(= 200 (:status (:resp %))))
                     (sort-by :at)
                     (map #(:body (:resp %)))
                     (apply str))]
    results))

(defn scenario-10
  "Run a CPU-heavy task in parallel with a load-reporting loop, then
   cancel when the blocker connection closes.

   Part 1: open /10?<id>; while it is open, hash SHA-512 in a tight loop.
   Part 2: every second, POST current process load to /10?<id>=<load>.
           2xx => done, 3xx => keep polling, 4xx => failure."
  [base-url]
  (.info logger "Scenario 10")
  (let [id        (str (random-uuid))
        cancelled (volatile! false)
        ;; OperatingSystemMXBean is the Sun-specific extended bean.
        os-bean   (java.lang.management.ManagementFactory/getPlatformMXBean
                    com.sun.management.OperatingSystemMXBean)
        cpus      (.availableProcessors (Runtime/getRuntime))]
    ;; Part 1a: SHA loop on a virtual thread.
    (run-on-vt
      (fn []
        (.info logger "Scenario 10: CPU hashing task started")
        (let [md (MessageDigest/getInstance "SHA-512")
              buf (byte-array 512)]
          (.nextBytes (Random.) buf)
          (loop [b buf]
            (if @cancelled
              :done
              (recur (.digest md b)))))))
    ;; Part 1b: blocker request - keep connection open then signal cancel.
    (let [blocker-cf (get-async (str base-url "/10?" id))
          _ (.whenComplete blocker-cf
              (reify BiConsumer
                (accept [_ _r _ex]
                  (.info logger "Scenario 10: blocker connection completed, signalling cancellation")
                  (vreset! cancelled true))))
          ;; Part 2: load-reporting loop until 2xx/4xx.
          poll (fn []
                 (.info logger "Scenario 10: load-reporting loop started")
                 (loop []
                   (let [load (* (.getProcessCpuLoad os-bean) cpus)
                         {:keys [status body]}
                         (try
                           (get-sync (str base-url "/10?" id "=" load))
                           (catch Exception _ {:status 500 :body ""}))]
                     (cond
                       (and (>= status 200) (< status 300))
                       (do (vreset! cancelled true)
                           body)

                       (and (>= status 300) (< status 400))
                       (do (Thread/sleep 1000) (recur))

                       :else
                       (do (vreset! cancelled true) nil)))))
          result (poll)]
      ;; Make sure the blocker is fully done so the server knows the loser left.
      (try (.join blocker-cf) (catch Exception _))
      result)))

(defn scenario-11
  "All-failures-handled race: race a single request against a nested
   race of two requests."
  [base-url]
  (.info logger "Scenario 11")
  (let [url (str base-url "/11")
        inner-future (CompletableFuture/supplyAsync
                       ^java.util.function.Supplier
                       (reify java.util.function.Supplier
                         (get [_]
                          (let [v (race-futures
                                     [(get-async url) (get-async url)])]
                            ;; race-futures returns the winning body or nil;
                            ;; we need to feed the outer race a "response-shaped"
                            ;; map so cf->chan can interpret it.
                            (if v
                               {:status 200 :body v}
                               {:status 500 :body ""}))))
                       ^java.util.concurrent.Executor (executor))]
    (race-futures
      [inner-future
       (get-async url)])))

(defn scenario-12
  "Race a retrying request against a plain one. Racer 1 waits for each
   Retry-After with alts!! on a timeout channel and the race's cancel
   channel, so losing cancels it while it waits. Its finally block makes the
   release request, and the race waits for both racers to stop before the
   after request, whose body is the result."
  [base-url]
  (.info logger "Scenario 12")
  (let [^HttpClient client (:client @http-client)
        id     (str (random-uuid))
        cancel (async/chan)
        send-async (fn [url]
                     (.sendAsync client (.build (HttpRequest/newBuilder (URI. url)))
                                 (HttpResponse$BodyHandlers/ofString)))
        ;; Sends a request and blocks until its response arrives, or until
        ;; `cancel` closes, in which case the request is cancelled, which
        ;; closes its connection, and nil is returned.
        get!   (fn [url]
                 (let [^CompletableFuture cf (send-async url)
                       done (async/promise-chan)]
                   (.whenComplete cf
                     (reify BiConsumer
                       (accept [_ resp ex]
                         (async/put! done (if ex {:ex ex} {:resp resp})))))
                   (let [[v ch] (async/alts!! [cancel done] :priority true)]
                     (if (= ch cancel)
                       (do (.cancel cf true) nil)
                       (:resp v)))))
        racer-1
        (async/thread
          (try
            (loop []
              (when-let [^HttpResponse resp (get! (str base-url "/12?attempt=" id))]
                (let [retry-after (.orElse (.firstValue (.headers resp) "Retry-After") nil)]
                  (cond
                    (= 200 (.statusCode resp))
                    (.body resp)

                    (and (= 503 (.statusCode resp)) retry-after)
                    (let [[_ ch] (async/alts!! [cancel (async/timeout (* 1000 (parse-long retry-after)))]
                                               :priority true)]
                      (when-not (= ch cancel)
                        (recur)))

                    :else nil))))
            (catch Exception e
              (.info logger (str "Scenario 12: racer 1 failed: " e))
              nil)
            (finally
              ;; Runs however racer 1 stops; racer 1 hasn't stopped until
              ;; the release response arrives.
              (.info logger "Scenario 12: racer 1 stopped, releasing")
              (try
                (.send client (.build (HttpRequest/newBuilder (URI. (str base-url "/12?release=" id))))
                       (HttpResponse$BodyHandlers/ofString))
                (catch Exception e
                  (.info logger (str "Scenario 12: release failed: " e)))))))
        racer-2
        (async/thread
          (try
            (when-let [^HttpResponse resp (get! (str base-url "/12?" id))]
              (when (= 200 (.statusCode resp))
                (.body resp)))
            (catch Exception _ nil)))]
    ;; The first racer to return a body wins (a racer that loses returns nil,
    ;; which closes its channel).
    (loop [pending #{racer-1 racer-2}]
      (when (seq pending)
        (let [[v ch] (async/alts!! (vec pending))]
          (when (nil? v)
            (recur (disj pending ch))))))
    ;; Cancel the loser and wait until both racers, including racer 1's
    ;; release, have stopped.
    (async/close! cancel)
    (async/<!! racer-1)
    (async/<!! racer-2)
    (.body ^HttpResponse
           (.send client (.build (HttpRequest/newBuilder (URI. (str base-url "/12?after=" id))))
                  (HttpResponse$BodyHandlers/ofString)))))

(defn scenario-13
  "Make 200 requests with at most 10 open at a time. A channel holding 10
   tokens bounds the window: a request takes a token before it's sent, and
   puts it back when it completes."
  [base-url]
  (.info logger "Scenario 13")
  (let [^HttpClient client (:client @http-client)
        id      (str (random-uuid))
        request (.build (HttpRequest/newBuilder (URI. (str base-url "/13?" id))))
        tokens  (async/chan 10)
        done    (async/chan 200)]
    (dotimes [_ 10] (async/>!! tokens :token))
    (dotimes [_ 200]
      ;; wait until fewer than 10 requests are open
      (async/<!! tokens)
      (.whenComplete (.sendAsync client request (HttpResponse$BodyHandlers/ofString))
        (reify BiConsumer
          (accept [_ _resp _ex]
            (async/put! tokens :token)
            (async/put! done :done)))))
    (dotimes [_ 200] (async/<!! done))
    (.body ^HttpResponse
           (.send client (.build (HttpRequest/newBuilder (URI. (str base-url "/13?result=" id))))
                  (HttpResponse$BodyHandlers/ofString)))))

(defn scenario-14
  "Request items 0 to 99 with at most 10 open at a time, using a channel of
   10 tokens. Each item is a go loop; each attempt races its response
   against a 1 s timeout channel with alts!. On timeout, the request's
   CompletableFuture is cancelled, which closes its connection, before the
   token is put back and the item is requested again."
  [base-url]
  (.info logger "Scenario 14")
  (let [^HttpClient client (:client @http-client)
        id     (str (random-uuid))
        tokens (async/chan 10)
        request-item
        (fn [item]
          (let [request (.build (HttpRequest/newBuilder (URI. (str base-url "/14?" id "=" item))))]
            (async/go-loop []
              (async/<! tokens)
              (let [^CompletableFuture cf (.sendAsync client request (HttpResponse$BodyHandlers/ofString))
                    done      (async/promise-chan)
                    _         (.whenComplete cf
                                (reify BiConsumer
                                  (accept [_ resp ex]
                                    (async/put! done (if ex {:ex ex} {:resp resp})))))
                    timed-out (async/timeout 1000)
                    [v ch]    (async/alts! [done timed-out])]
                (when (= ch timed-out)
                  (.cancel cf true))
                (async/>! tokens :token)
                (cond
                  (= ch timed-out)
                  (do (.info logger (str "Scenario 14: item " item " timed out, retrying"))
                      (recur))

                  (and (:resp v) (= 200 (.statusCode ^HttpResponse (:resp v))))
                  :ok

                  :else
                  (do (.info logger (str "Scenario 14: item " item " failed: " (or (:ex v) (.statusCode ^HttpResponse (:resp v)))))
                      :failed))))))]
    (dotimes [_ 10] (async/>!! tokens :token))
    (async/<!! (async/into [] (async/merge (mapv request-item (range 100)))))
    (.body ^HttpResponse
           (.send client (.build (HttpRequest/newBuilder (URI. (str base-url "/14?result=" id))))
                  (HttpResponse$BodyHandlers/ofString)))))

(defn scenario-15
  "Make 5 requests that must all succeed, failing fast: each request is a go
   block that races its response against a shared cancel channel. The first
   failure closes the cancel channel, so the other go blocks cancel their
   requests' CompletableFutures, which closes their connections. The result
   request is made once all 5 go blocks have stopped."
  [base-url]
  (.info logger "Scenario 15")
  (let [^HttpClient client (:client @http-client)
        id      (str (random-uuid))
        request (.build (HttpRequest/newBuilder (URI. (str base-url "/15?" id))))
        cancel  (async/chan)
        task    (fn []
                  (let [^CompletableFuture cf (.sendAsync client request (HttpResponse$BodyHandlers/ofString))
                        done (async/promise-chan)]
                    (.whenComplete cf
                      (reify BiConsumer
                        (accept [_ resp ex]
                          (async/put! done (if ex {:ex ex} {:resp resp})))))
                    (async/go
                      (let [[v ch] (async/alts! [cancel done] :priority true)]
                        (cond
                          (= ch cancel)
                          (do (.cancel cf true) :cancelled)

                          (and (:resp v) (= 200 (.statusCode ^HttpResponse (:resp v))))
                          :ok

                          :else
                          (do (async/close! cancel) :failed))))))
        results (async/<!! (async/into [] (async/merge (vec (repeatedly 5 task)))))]
    (.info logger (str "Scenario 15: " results))
    (.body ^HttpResponse
           (.send client (.build (HttpRequest/newBuilder (URI. (str base-url "/15?result=" id))))
                  (HttpResponse$BodyHandlers/ofString)))))

;; ---------------------------------------------------------------------------
;; Entry point
;; ---------------------------------------------------------------------------

(def scenarios
  [scenario-1 scenario-2 scenario-3 scenario-4 scenario-5 scenario-6
   scenario-7 scenario-8 scenario-9 scenario-10 scenario-11 scenario-12
   scenario-13 scenario-14 scenario-15])

(defn -main
  "With no arguments, runs all scenarios against http://localhost:8080.
   With a scenario number and a base URL, runs that scenario and prints its result."
  [& args]
  (let [[base-url to-run]
        (case (count args)
          0 ["http://localhost:8080" scenarios]
          2 (let [n (parse-long (first args))]
              (if (and n (<= 1 n (count scenarios)))
                [(str/replace (second args) #"/+$" "") [(nth scenarios (dec n))]]
                (do (binding [*out* *err*]
                      (println "usage: easyracer [<scenario 1-15> <base url>]"))
                    (System/exit 2))))
          (do (binding [*out* *err*]
                (println "usage: easyracer [<scenario 1-15> <base url>]"))
              (System/exit 2)))]
    (doseq [scenario to-run]
      (println (scenario base-url)))
    (flush)
    ;; leftover requests or threads must not keep the JVM running
    (System/exit 0)))

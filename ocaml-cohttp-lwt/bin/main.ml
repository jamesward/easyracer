(* Easy Racer scenarios with Lwt and cohttp-lwt-unix.

   Requests go through [Cohttp_lwt_unix.Connection] instead of
   [Cohttp_lwt_unix.Client]: the client's promises can't be cancelled and don't
   close their connections, so each scenario opens its own connection per
   request and closes it when the request is cancelled. *)

open Lwt.Syntax
open Cohttp_lwt_unix

(* 1. Race 2 concurrent requests *)
let scenario1 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ request (); request () ]

(* 2. Race 2 concurrent requests, where one produces a connection error *)
let scenario2 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins, so the connection error loses; the others
     are cancelled, and the race ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ request (); request () ]

(* 3. Race 10,000 concurrent requests, where one produces a connection error *)
let scenario3 url =
  let uri = url "" in
  let ctx = Lazy.force Net.default_ctx in
  (* resolve the server's address once, not once per request *)
  let* endp = Net.resolve ~ctx uri in
  let get () =
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get () in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race (List.init 10_000 (fun _ -> request ()))

(* 4. Race 2 concurrent requests but 1 of them should have a 1 second timeout *)
let scenario4 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  (* the timeout cancels the request, which closes its connection *)
  race [ Lwt_unix.with_timeout 1.0 request; request () ]

(* 5. Race 2 concurrent requests where a non-200 response is a loser *)
let scenario5 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  (* a non-200 response is a failure, so it loses *)
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ request (); request () ]

(* 6. Race 3 concurrent requests where a non-200 response is a loser *)
let scenario6 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  (* a non-200 response is a failure, so it loses *)
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ request (); request (); request () ]

(* 7. Start a request, wait at least 3 seconds then start a second request
   (hedging) *)
let scenario7 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  let hedge =
    let* () = Lwt_unix.sleep 3.0 in
    request ()
  in
  race [ request (); hedge ]

(* 8. Race 2 concurrent requests that "use" a resource which is obtained and
   released through other requests *)
let scenario8 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request query =
    let* status, body = get (url query) in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* open the resource, use it, and close it even when the use fails or is
     cancelled *)
  let racer () =
    let* id = request "open" in
    Lwt.finalize
      (fun () -> request ("use=" ^ id))
      (fun () ->
        Lwt.catch
          (fun () -> Lwt.map ignore (request ("close=" ^ id)))
          (fun _ -> Lwt.return_unit))
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ racer (); racer () ]

(* 9. Make 10 concurrent requests where some return a 200 response with part of
   the answer, and the others don't *)
let scenario9 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  (* the parts, most recent first *)
  let parts = ref [] in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then parts := body :: !parts;
    Lwt.return_unit
  in
  let* () = Lwt.join (List.init 10 (fun _ -> request ())) in
  Lwt.return (String.concat "" (List.rev !parts))

(* 10. Run a computationally heavy task in parallel to another task, and cancel
   it when the other task ends *)
let scenario10 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let random = Random.State.make_self_init () in
  let id = Printf.sprintf "%08x%08x" (Random.State.bits random) (Random.State.bits random) in
  let cores = Domain.recommended_domain_count () in
  (* Part 1: one domain per core, computing a pseudo-random sequence until
     they're stopped. The loop doesn't allocate: allocating (e.g. repeated
     hashing) makes every domain stop for each minor collection, which leaves
     cores idle when one of the domains' threads isn't scheduled *)
  let stop = Atomic.make false in
  let busy () =
    let x = ref 1 in
    while not (Atomic.get stop) do
      x := (!x * 1103515245) + 12345
    done;
    ignore (Sys.opaque_identity !x)
  in
  let workers = List.init cores (fun _ -> Domain.spawn busy) in
  let stop_workers () =
    if not (Atomic.exchange stop true) then List.iter Domain.join workers
  in
  (* the heavy work stops when the request's connection closes *)
  let blocker =
    Lwt.finalize
      (fun () -> Lwt.map ignore (get (url id)))
      (fun () ->
        stop_workers ();
        Lwt.return_unit)
  in
  (* Part 2: every second, report the process load since the previous report *)
  let cpu_time () =
    let times = Unix.times () in
    times.Unix.tms_utime +. times.Unix.tms_stime
  in
  let rec report previous_wall previous_cpu =
    let* () = Lwt_unix.sleep 1.0 in
    let wall = Unix.gettimeofday () in
    let cpu = cpu_time () in
    let load =
      Float.min 1.0
        ((cpu -. previous_cpu) /. ((wall -. previous_wall) *. float_of_int cores))
    in
    let* status, body = get (url (Printf.sprintf "%s=%.3f" id load)) in
    Printf.eprintf "load %.3f: status %d\n%!" load status;
    if status >= 200 && status < 300 then Lwt.return body
    else if status >= 300 && status < 400 then report wall cpu
    else Lwt.fail_with (Printf.sprintf "status %d: %s" status body)
  in
  let start_wall = Unix.gettimeofday () in
  let start_cpu = cpu_time () in
  Lwt.finalize
    (fun () -> report start_wall start_cpu)
    (fun () ->
      Lwt.cancel blocker;
      stop_workers ();
      Lwt.return_unit)

(* 11. Race a request with another race of 2 requests, where all the racers of
   the inner race fail *)
let scenario11 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let request () =
    let* status, body = get (url "") in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins, and the race fails when all its racers
     fail; the others are cancelled, and the race ends once they have stopped *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  race [ request (); race [ request (); request () ] ]

(* 12. Race a request that is retried after a delay with a plain request; the
   loser is cancelled while it waits to retry, and the race ends after its
   cleanup *)
let scenario12 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             ( Cohttp.Code.code_of_status (Cohttp.Response.status resp),
               Cohttp.Response.headers resp,
               body ))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let random = Random.State.make_self_init () in
  let id = Printf.sprintf "%08x%08x" (Random.State.bits random) (Random.State.bits random) in
  (* Racer 1: retries after a 503 with Retry-After; its cleanup releases the
     attempt, and it hasn't stopped until the release response arrives *)
  let retrying () =
    let rec attempt () =
      let* status, headers, body = get (url ("attempt=" ^ id)) in
      if status = 200 then Lwt.return body
      else
        match Option.bind (Cohttp.Header.get headers "retry-after") int_of_string_opt with
        | Some seconds when status = 503 ->
            let* () = Lwt_unix.sleep (float_of_int seconds) in
            attempt ()
        | _ -> Lwt.fail_with (Printf.sprintf "status %d" status)
    in
    Lwt.finalize attempt (fun () ->
        Lwt.catch
          (fun () -> Lwt.map ignore (get (url ("release=" ^ id))))
          (fun _ -> Lwt.return_unit))
  in
  (* Racer 2 *)
  let plain () =
    let* status, _, body = get (url id) in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; the others are cancelled, and the race
     ends once they have stopped, including their cleanup *)
  let race racers =
    let winner, resolver = Lwt.task () in
    let remaining = ref (List.length racers) in
    List.iter
      (fun racer ->
        Lwt.on_any racer
          (fun value ->
            if Lwt.is_sleeping winner then Lwt.wakeup_later resolver value)
          (fun e ->
            decr remaining;
            if !remaining = 0 && Lwt.is_sleeping winner then
              Lwt.wakeup_later_exn resolver e))
      racers;
    Lwt.finalize
      (fun () -> winner)
      (fun () ->
        List.iter Lwt.cancel racers;
        Lwt.join
          (List.map
             (fun racer ->
               Lwt.catch (fun () -> Lwt.map ignore racer) (fun _ -> Lwt.return_unit))
             racers))
  in
  let* _winner = race [ retrying (); plain () ] in
  let* _, _, body = get (url ("after=" ^ id)) in
  Lwt.return body

(* 13. Make 200 requests, with at most 10 open at a time *)
let scenario13 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let random = Random.State.make_self_init () in
  let id = Printf.sprintf "%08x%08x" (Random.State.bits random) (Random.State.bits random) in
  let request () =
    let* status, _ = get (url id) in
    if status = 200 then Lwt.return_unit
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* a pool of 10 permits: each request holds one while it's open *)
  let permits = Lwt_pool.create 10 (fun () -> Lwt.return_unit) in
  let* () =
    Lwt.join (List.init 200 (fun _ -> Lwt_pool.use permits request))
  in
  let* _, body = get (url ("result=" ^ id)) in
  Lwt.return body

(* 14. Make a request for each of 100 items, with at most 10 open at a time, and
   retry the requests that time out after 1 second *)
let scenario14 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let random = Random.State.make_self_init () in
  let id = Printf.sprintf "%08x%08x" (Random.State.bits random) (Random.State.bits random) in
  let request item () =
    let* status, _ = get (url (Printf.sprintf "%s=%d" id item)) in
    if status = 200 then Lwt.return_unit
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* a pool of 10 permits: each attempt holds one while it's open *)
  let permits = Lwt_pool.create 10 (fun () -> Lwt.return_unit) in
  (* the timeout cancels the attempt, which closes its connection before its
     permit is released; then the item is requested again *)
  let rec fetch item =
    Lwt.catch
      (fun () ->
        Lwt_pool.use permits (fun () ->
            Lwt_unix.with_timeout 1.0 (request item)))
      (function Lwt_unix.Timeout -> fetch item | e -> Lwt.reraise e)
  in
  let* () = Lwt.join (List.init 100 fetch) in
  let* _, body = get (url ("result=" ^ id)) in
  Lwt.return body

(* 15. Make 5 concurrent requests that all need to succeed; the first failure
   cancels the others *)
let scenario15 url =
  let get uri =
    let ctx = Lazy.force Net.default_ctx in
    let* endp = Net.resolve ~ctx uri in
    let* connection = Connection.connect ~ctx endp in
    let response, resolver = Lwt.task () in
    (* cancelling the request closes its connection *)
    Lwt.on_cancel response (fun () -> Connection.close connection);
    Lwt.on_any
      (Lwt.apply
         (fun () ->
           let* resp, body = Connection.call connection `GET uri in
           let* body = Cohttp_lwt.Body.to_string body in
           Lwt.return
             (Cohttp.Code.code_of_status (Cohttp.Response.status resp), body))
         ())
      (fun result ->
        Connection.close connection;
        Lwt.wakeup_later resolver result)
      (fun e ->
        Connection.close connection;
        Lwt.wakeup_later_exn resolver e);
    response
  in
  let random = Random.State.make_self_init () in
  let id = Printf.sprintf "%08x%08x" (Random.State.bits random) (Random.State.bits random) in
  let request () =
    let* status, body = get (url id) in
    if status = 200 then Lwt.return body
    else Lwt.fail_with (Printf.sprintf "status %d" status)
  in
  (* the first failure cancels all the requests, and the group ends once they
     have all stopped *)
  let all requests =
    let failure = ref None in
    List.iter
      (fun request ->
        Lwt.on_failure request (fun e ->
            if Option.is_none !failure then (
              failure := Some e;
              List.iter Lwt.cancel requests)))
      requests;
    let* () =
      Lwt.join
        (List.map
           (fun request ->
             Lwt.catch (fun () -> Lwt.map ignore request) (fun _ -> Lwt.return_unit))
           requests)
    in
    match !failure with
    | Some e -> Lwt.fail e
    | None -> Lwt.map (fun _ -> ()) (Lwt.all requests)
  in
  let* () =
    Lwt.catch
      (fun () -> all (List.init 5 (fun _ -> request ())))
      (fun e ->
        (* expected: one of the requests failed *)
        prerr_endline ("the group failed: " ^ Printexc.to_string e);
        Lwt.return_unit)
  in
  let* _, body = get (url ("result=" ^ id)) in
  Lwt.return body

let scenarios =
  [|
    scenario1; scenario2; scenario3; scenario4; scenario5; scenario6; scenario7;
    scenario8; scenario9; scenario10; scenario11; scenario12; scenario13;
    scenario14; scenario15;
  |]

(* <base url>/<scenario number>, plus ?<query> when the query isn't empty *)
let scenario_url base_url number query =
  Uri.of_string
    (Printf.sprintf "%s/%d%s" base_url number
       (if query = "" then "" else "?" ^ query))

let () =
  match Sys.argv with
  | [| _; number; base_url |]
    when Option.fold ~none:false
           ~some:(fun n -> n >= 1 && n <= Array.length scenarios)
           (int_of_string_opt number) ->
      (* a write to a connection the server closed fails instead of killing
         the process *)
      Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
      let number = int_of_string number in
      let base_url =
        if String.ends_with ~suffix:"/" base_url then
          String.sub base_url 0 (String.length base_url - 1)
        else base_url
      in
      let result =
        try Lwt_main.run (scenarios.(number - 1) (scenario_url base_url number))
        with e ->
          prerr_endline ("scenario failed: " ^ Printexc.to_string e);
          exit 1
      in
      print_endline result;
      (* exit even if promises or connections are still around *)
      exit 0
  | _ ->
      Printf.eprintf "usage: %s <scenario 1-%d> <base url>\n" Sys.argv.(0)
        (Array.length scenarios);
      exit 2

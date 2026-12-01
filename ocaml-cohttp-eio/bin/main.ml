(* Easy Racer scenarios with Eio and cohttp-eio.

   Each request runs in its own switch: cohttp-eio attaches the request's
   connection to that switch, so when a request's fiber is cancelled (it lost
   a race or timed out), the switch ends and closes the connection. *)

open Eio.Std

(* 1. Race 2 concurrent requests *)
let scenario1 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  (* the first racer to succeed wins; Fiber.any cancels the others and
     returns once they have stopped. A failed racer waits to be cancelled,
     unless it's the last one *)
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; request ]

(* 2. Race 2 concurrent requests, where one produces a connection error *)
let scenario2 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; request ]

(* 3. Race 10,000 concurrent requests, where one produces a connection error *)
let scenario3 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race (List.init 10_000 (fun _ -> request))

(* 4. Race 2 concurrent requests but 1 of them should have a 1 second timeout *)
let scenario4 env client url =
  let clock = Eio.Stdenv.clock env in
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  (* the timeout cancels the request, which closes its connection *)
  let request_with_timeout () = Eio.Time.with_timeout_exn clock 1.0 request in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; request_with_timeout ]

(* 5. Race 2 concurrent requests where a non-200 response is a loser *)
let scenario5 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; request ]

(* 6. Race 3 concurrent requests where a non-200 response is a loser *)
let scenario6 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; request; request ]

(* 7. Start a request, wait at least 3 seconds then start a second request
   (hedging) *)
let scenario7 env client url =
  let clock = Eio.Stdenv.clock env in
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let hedge () =
    Eio.Time.sleep clock 3.0;
    request ()
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; hedge ]

(* 8. Race 2 concurrent requests that "use" a resource which is obtained and
   released through other requests *)
let scenario8 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request query =
    match get (url query) with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "%s: status %d" query status)
  in
  let use_resource () =
    let id = request "open" in
    (* the resource is closed however the use ends, even when it's cancelled *)
    Fun.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
            try ignore (request ("close=" ^ id))
            with e -> traceln "close failed: %s" (Printexc.to_string e)))
      (fun () -> request ("use=" ^ id))
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ use_resource; use_resource ]

(* 9. Make 10 concurrent requests where some return a 200 response with part of
   the answer *)
let scenario9 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  (* the 200 responses' bodies, in the order they arrived *)
  let parts = ref [] in
  Fiber.all
    (List.init 10 (fun _ () ->
         match get (url "") with
         | 200, body -> parts := body :: !parts
         | status, _ -> traceln "status %d" status
         | exception e -> traceln "request failed: %s" (Printexc.to_string e)));
  String.concat "" (List.rev !parts)

(* 10. Run a computationally heavy task in parallel to another task, and cancel
   it when the other task ends *)
let scenario10 env client url =
  let clock = Eio.Stdenv.clock env in
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let random = Random.State.make_self_init () in
  let id =
    Printf.sprintf "%08x%08x" (Random.State.bits random)
      (Random.State.bits random)
  in
  let cores = Domain.recommended_domain_count () in
  (* Part 1: one domain per core, computing a pseudo-random sequence until
     they're stopped. The loop doesn't allocate: allocating (e.g. repeated
     hashing) makes every domain stop for each minor collection, which leaves
     cores idle *)
  let stop = Atomic.make false in
  let busy () =
    let x = ref 1 in
    while not (Atomic.get stop) do
      x := (!x * 1103515245) + 12345
    done;
    ignore (Sys.opaque_identity !x)
  in
  let workers () =
    Fiber.all
      (List.init cores (fun _ () -> Eio.Domain_manager.run domain_mgr busy))
  in
  (* the heavy work stops when the request's connection closes, or when the
     request is cancelled *)
  let blocker () =
    Fun.protect
      ~finally:(fun () -> Atomic.set stop true)
      (fun () ->
        let status, _ = get (url id) in
        traceln "blocking request: status %d" status)
  in
  let part1 () = Fiber.both workers blocker in
  (* Part 2: every second, report the process load since the previous report *)
  let cpu_time () =
    let times = Unix.times () in
    times.Unix.tms_utime +. times.Unix.tms_stime
  in
  let rec report previous_wall previous_cpu =
    Eio.Time.sleep clock 1.0;
    let wall = Unix.gettimeofday () in
    let cpu = cpu_time () in
    let load =
      Float.min 1.0
        ((cpu -. previous_cpu)
        /. ((wall -. previous_wall) *. float_of_int cores))
    in
    let status, body = get (url (Printf.sprintf "%s=%.3f" id load)) in
    traceln "load %.3f (%d cores): status %d" load cores status;
    if status >= 200 && status < 300 then body
    else if status >= 300 && status < 400 then report wall cpu
    else failwith (Printf.sprintf "status %d: %s" status body)
  in
  let part2 () = report (Unix.gettimeofday ()) (cpu_time ()) in
  (* the result is Part 2's; if Part 1 ends first it waits to be cancelled,
     and when Part 2 ends, Part 1 is cancelled *)
  Fiber.first
    (fun () ->
      part1 ();
      Fiber.await_cancel ())
    part2

(* 11. Race a request with another race of 2 requests, where all the racers of
   the inner race fail *)
let scenario11 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let request () =
    match get (url "") with
    | 200, body -> body
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  race [ request; (fun () -> race [ request; request ]) ]

(* 12. Race a request that is retried after a delay with a plain request; the
   loser is cancelled while it waits to retry, and the code after the race runs
   once the loser's cleanup is done *)
let scenario12 env client url =
  let clock = Eio.Stdenv.clock env in
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    ( Http.Status.to_int (Http.Response.status resp),
      Http.Response.headers resp,
      body )
  in
  let random = Random.State.make_self_init () in
  let id =
    Printf.sprintf "%08x%08x" (Random.State.bits random)
      (Random.State.bits random)
  in
  (* Racer 1: retries after Retry-After; when it stops for any reason,
     including cancellation, its cleanup makes the release request, and it
     hasn't stopped until that response arrives *)
  let racer1 () =
    let release () =
      Eio.Cancel.protect (fun () ->
          match get (url ("release=" ^ id)) with
          | status, _, _ -> traceln "release: status %d" status
          | exception e -> traceln "release failed: %s" (Printexc.to_string e))
    in
    let rec attempt () =
      match get (url ("attempt=" ^ id)) with
      | 200, _, body -> body
      | 503, headers, _ ->
          let seconds =
            Option.bind (Http.Header.get headers "retry-after") (fun s ->
                float_of_string_opt (String.trim s))
            |> Option.value ~default:1.0
          in
          Eio.Time.sleep clock seconds;
          attempt ()
      | status, _, _ -> failwith (Printf.sprintf "attempt: status %d" status)
    in
    Fun.protect ~finally:release attempt
  in
  (* Racer 2 *)
  let racer2 () =
    match get (url id) with
    | 200, _, body -> body
    | status, _, _ -> failwith (Printf.sprintf "status %d" status)
  in
  let race racers =
    let remaining = ref (List.length racers) in
    Fiber.any
      (List.map
         (fun racer () ->
           try racer () with
           | Eio.Cancel.Cancelled _ as e -> raise e
           | e ->
               decr remaining;
               if !remaining = 0 then raise e
               else (
                 traceln "racer failed: %s" (Printexc.to_string e);
                 Fiber.await_cancel ()))
         racers)
  in
  (* Fiber.any returns once the loser has stopped, including its cleanup *)
  (try ignore (race [ racer1; racer2 ])
   with e -> traceln "race failed: %s" (Printexc.to_string e));
  match get (url ("after=" ^ id)) with
  | status, _, body when status >= 200 && status < 300 -> body
  | status, _, body -> Printf.sprintf "status %d: %s" status body

(* 13. Make 200 requests, with at most 10 open at a time *)
let scenario13 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let random = Random.State.make_self_init () in
  let id =
    Printf.sprintf "%08x%08x" (Random.State.bits random)
      (Random.State.bits random)
  in
  (* at most 10 fibers run at once, and the next starts as soon as one ends *)
  Fiber.List.iter ~max_fibers:10
    (fun _ ->
      match get (url id) with
      | 200, _ -> ()
      | status, _ -> failwith (Printf.sprintf "status %d" status))
    (List.init 200 Fun.id);
  match get (url ("result=" ^ id)) with
  | status, body when status >= 200 && status < 300 -> body
  | status, body -> Printf.sprintf "status %d: %s" status body

(* 14. Make a request for each of 100 items, with at most 10 open at a time, and
   a 1 second timeout for each request, after which the item is requested again *)
let scenario14 env client url =
  let clock = Eio.Stdenv.clock env in
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let random = Random.State.make_self_init () in
  let id =
    Printf.sprintf "%08x%08x" (Random.State.bits random)
      (Random.State.bits random)
  in
  (* each item makes one request at a time, so at most 10 are open *)
  let rec request item =
    (* the timeout cancels the request, which closes its connection *)
    match
      Eio.Time.with_timeout clock 1.0 (fun () ->
          Ok (get (url (Printf.sprintf "%s=%d" id item))))
    with
    | Ok (200, _) -> ()
    | Ok (status, _) -> failwith (Printf.sprintf "item %d: status %d" item status)
    | Error `Timeout -> request item
  in
  Fiber.List.iter ~max_fibers:10 request (List.init 100 Fun.id);
  match get (url ("result=" ^ id)) with
  | status, body when status >= 200 && status < 300 -> body
  | status, body -> Printf.sprintf "status %d: %s" status body

(* 15. Make 5 concurrent requests that all need to succeed; the first failure
   cancels the others and ends the group *)
let scenario15 _env client url =
  let get uri =
    Eio.Switch.run @@ fun sw ->
    let resp, body = Cohttp_eio.Client.get client ~sw uri in
    let body = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    (Http.Status.to_int (Http.Response.status resp), body)
  in
  let random = Random.State.make_self_init () in
  let id =
    Printf.sprintf "%08x%08x" (Random.State.bits random)
      (Random.State.bits random)
  in
  let request () =
    match get (url id) with
    | 200, _ -> ()
    | status, _ -> failwith (Printf.sprintf "status %d" status)
  in
  (* Fiber.all cancels the other fibers when one fails, and raises the failure
     once they have stopped *)
  (try Fiber.all (List.init 5 (fun _ -> request))
   with e -> traceln "group failed: %s" (Printexc.to_string e));
  match get (url ("result=" ^ id)) with
  | status, body when status >= 200 && status < 300 -> body
  | status, body -> Printf.sprintf "status %d: %s" status body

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
        try
          Eio_main.run @@ fun env ->
          (* the HTTP client, without HTTPS. Cohttp_eio.Client.make connects
             only to the first address the host resolves to, and "localhost"
             is often ::1 first while the server only listens on 127.0.0.1;
             this client tries each address in turn. *)
          let net = Eio.Stdenv.net env in
          let client =
            Cohttp_eio.Client.make_generic (fun ~sw uri ->
                let host = Option.get (Uri.host uri) in
                let service =
                  string_of_int (Option.value (Uri.port uri) ~default:80)
                in
                let rec connect = function
                  | [] -> failwith ("no address to connect to for " ^ host)
                  | [ addr ] -> Eio.Net.connect ~sw net addr
                  | addr :: rest -> (
                      try Eio.Net.connect ~sw net addr
                      with Eio.Io (Eio.Net.E (Connection_failure _), _) ->
                        connect rest)
                in
                connect (Eio.Net.getaddrinfo_stream ~service net host))
          in
          scenarios.(number - 1) env client (scenario_url base_url number)
        with e ->
          prerr_endline ("scenario failed: " ^ Printexc.to_string e);
          exit 1
      in
      print_endline result;
      (* exit even if fibers, domains or connections are still around *)
      exit 0
  | _ ->
      Printf.eprintf "usage: %s <scenario 1-%d> <base url>\n" Sys.argv.(0)
        (Array.length scenarios);
      exit 2

defmodule EasyRacer.Scenarios do
  require Logger

  @moduledoc """
  Easy Racer HTTP client. This module implements the obstacle scenarios from the
  [Easy Racer](https://github.com/jamesward/easyracer) suite.
  """

  ####################
  # Helper functions #
  ####################

  # Run every request in parallel, take the first successful `{:ok, text}` from any task (or
  # timeout), then kill the rest so leftover work cannot linger.
  defp race(requests, timeout_ms \\ 120_000) when is_list(requests) do
    case race_result(requests, timeout_ms) do
      {:ok, text} -> text
      {:error, _reason} -> "left"
    end
  end

  # Like `race/2`, but returns `{:ok, text}` for the winner, or `{:error, reason}` when every
  # racer failed or the deadline passed.
  defp race_result(requests, timeout_ms) when is_list(requests) do
    tasks =
      Enum.map(requests, fn
        fun when is_function(fun, 0) ->
          Task.async(fun)

        {url, opts} when is_binary(url) and is_list(opts) ->
          Task.async(fn -> http_get_exclusive(url, opts) end)

        url when is_binary(url) ->
          Task.async(fn -> http_get_exclusive(url) end)
      end)

    try do
      await_first_success(tasks, System.monotonic_time(:millisecond) + timeout_ms)
    after
      Enum.each(tasks, &Task.shutdown(&1, :brutal_kill))
    end
  end

  # Unwrap `await_first_success/2`, with `"left"` as the loss marker.
  defp await_winner(tasks, deadline_ms) do
    case await_first_success(tasks, deadline_ms) do
      {:ok, text} -> text
      {:error, _reason} -> "left"
    end
  end

  # Split `tasks` into the task whose `.ref` matches `ref` (if any) and the rest; used when
  # correlating `Task` messages with the still-running task list.
  defp pop_task_by_ref(tasks, ref) do
    {matches, remaining} = Enum.split_with(tasks, &(&1.ref == ref))
    {List.first(matches), remaining}
  end

  # Poll the caller mailbox for task replies: return the first successful `{:ok, text}`;
  # drop failed or irrelevant replies and crashed tasks; if the deadline passes or no tasks
  # remain, return an error.
  defp await_first_success([], _deadline_ms), do: {:error, :all_failed}

  defp await_first_success(tasks, deadline_ms) do
    now = System.monotonic_time(:millisecond)

    if now > deadline_ms do
      {:error, :timeout}
    else
      receive do
        {ref, {:ok, text}} when is_reference(ref) ->
          case pop_task_by_ref(tasks, ref) do
            {nil, _remaining} ->
              await_first_success(tasks, deadline_ms)

            {_task, _remaining} ->
              Process.demonitor(ref, [:flush])
              {:ok, text}
          end

        {ref, _result} ->
          case pop_task_by_ref(tasks, ref) do
            {nil, _remaining} ->
              await_first_success(tasks, deadline_ms)

            {_task, remaining} ->
              Process.demonitor(ref, [:flush])
              await_first_success(remaining, deadline_ms)
          end

        {:DOWN, ref, :process, _pid, _reason} ->
          case pop_task_by_ref(tasks, ref) do
            {nil, _remaining} ->
              await_first_success(tasks, deadline_ms)

            {_task, remaining} ->
              await_first_success(remaining, deadline_ms)
          end
      after
        max(0, min(deadline_ms - now, 1_000)) ->
          await_first_success(tasks, deadline_ms)
      end
    end
  end

  # One socket per request: required for scenario 1 (first response waits for the
  # second connection at the server).
  defp http_get_exclusive(url, opts \\ []) when is_binary(url) and is_list(opts) do
    case http_get_response_exclusive(url, opts) do
      {:ok, %{status: status, body: body}} when status in 200..299 ->
        {:ok, String.trim(body)}

      {:ok, %{}} ->
        {:error, :status}

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Minimal HTTP GET over a fresh TCP socket: connect, send request bytes, read until a
  # parsed response or recv deadline; always shut down the socket afterward.
  defp http_get_response_exclusive(url, opts \\ []) when is_binary(url) and is_list(opts) do
    uri = URI.parse(url)

    port = uri.port || default_port(uri.scheme)
    host = uri.host |> to_charlist()
    path = (uri.path || "/") <> query_string(uri.query)

    recv_timeout_ms = Keyword.get(opts, :recv_timeout_ms, 120_000)
    recv_deadline_ms = System.monotonic_time(:millisecond) + recv_timeout_ms

    tcp_opts = [:binary, active: false, packet: :raw]

    case :gen_tcp.connect(host, port, tcp_opts, :timer.seconds(10)) do
      {:ok, sock} ->
        try do
          req = request_bytes(uri, path, port)

          with :ok <- :gen_tcp.send(sock, req),
               {:ok, response} <- recv_response(sock, <<>>, recv_deadline_ms) do
            {:ok, update_in(response.body, &String.trim/1)}
          else
            {:error, reason} -> {:error, reason}
            _ -> {:error, :http}
          end
        after
          :gen_tcp.shutdown(sock, :read_write)
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Incremental HTTP response read: recv chunks into `acc` until `parse_http_response/1`
  # succeeds, fails, or the overall recv deadline is exceeded.
  defp recv_response(sock, acc, recv_deadline_ms) do
    now = System.monotonic_time(:millisecond)

    if now >= recv_deadline_ms do
      {:error, :timeout}
    else
      chunk_timeout = min(max(recv_deadline_ms - now, 1), 60_000)

      case :gen_tcp.recv(sock, 0, chunk_timeout) do
        {:ok, data} when data != <<>> ->
          next = acc <> data

          case parse_http_response(next) do
            {:ok, response} -> {:ok, response}
            :more -> recv_response(sock, next, recv_deadline_ms)
            {:error, _} = e -> e
          end

        {:ok, <<>>} ->
          parse_http_response(acc)

        {:error, :closed} ->
          parse_http_response(acc)

        {:error, _} = e ->
          e
      end
    end
  end

  # Default TCP port when the URL omits an explicit `:port`.
  defp default_port("https"), do: 443
  defp default_port(_), do: 80

  # Append `?query` to a path, or `""` when there is no query component.
  defp query_string(nil), do: ""
  defp query_string(q), do: "?" <> q

  # Minimal HTTP/1.1 GET request bytes (Host + Connection: close) for `:gen_tcp.send/2`.
  defp request_bytes(uri, path, port) do
    host = uri.host
    scheme = uri.scheme || "http"
    default = default_port(scheme)

    host_header =
      if port == default, do: host, else: "#{host}:#{port}"

    [
      "GET ",
      path,
      " HTTP/1.1\r\nHost: ",
      host_header,
      "\r\nConnection: close\r\n\r\n"
    ]
  end

  # Split raw bytes into status + headers and body; return `:more` until `\r\n\r\n` is present.
  defp parse_http_response(data) do
    case :binary.split(data, <<"\r\n\r\n">>, []) do
      [headers, body] ->
        header_lines = String.split(headers, <<"\r\n">>)

        case List.first(header_lines) do
          <<"HTTP/1.1 ", status::binary-size(3), _::binary>> ->
            parse_status_line(status, header_lines, body)

          <<"HTTP/1.0 ", status::binary-size(3), _::binary>> ->
            parse_status_line(status, header_lines, body)

          _ ->
            {:error, :parse}
        end

      _ ->
        :more
    end
  end

  # Parse numeric status and combine with `parse_body/2` into a response map (or `:more`/error).
  defp parse_status_line(status, header_lines, body) do
    status = String.to_integer(status)

    case parse_body(header_lines, body) do
      {:ok, parsed_body} -> {:ok, %{status: status, body: parsed_body}}
      :more -> :more
      {:error, _} = e -> e
    end
  end

  # Resolve body from headers: full body when `Content-Length` is satisfied, or chunked decode.
  defp parse_body(header_lines, body) do
    headers =
      header_lines
      |> Enum.drop(1)
      |> Map.new(fn line ->
        case String.split(line, ":", parts: 2) do
          [key, value] -> {String.downcase(key), String.trim(value)}
          [key] -> {String.downcase(key), ""}
        end
      end)

    cond do
      length = headers["content-length"] ->
        length = String.to_integer(length)

        if byte_size(body) >= length do
          {:ok, binary_part(body, 0, length)}
        else
          :more
        end

      String.downcase(headers["transfer-encoding"] || "") =~ "chunked" ->
        decode_chunked(body)

      true ->
        :more
    end
  end

  # HTTP/1.1 chunked transfer: read hex size lines and chunk data until a zero-length chunk.
  defp decode_chunked(body), do: decode_chunked(body, <<>>)

  defp decode_chunked(body, acc) do
    case :binary.split(body, <<"\r\n">>, []) do
      [size_hex, rest] ->
        size_hex = size_hex |> String.split(";", parts: 2) |> hd()

        with {size, ""} <- Integer.parse(size_hex, 16),
             true <- byte_size(rest) >= size + 2 do
          chunk = binary_part(rest, 0, size)
          after_chunk = binary_part(rest, size + 2, byte_size(rest) - size - 2)

          if size == 0 do
            {:ok, acc}
          else
            decode_chunked(after_chunk, acc <> chunk)
          end
        else
          _ -> :more
        end

      _ ->
        :more
    end
  end

  # Join base URL and path with a single slash boundary (trims base, ensures path starts with `/`).
  defp join_url(base, path) do
    base = String.trim_trailing(base, "/")
    path = if String.starts_with?(path, "/"), do: path, else: "/" <> path
    base <> path
  end

  #############
  # Scenarios #
  #############

  @doc """
  Scenario 1: race two concurrent requests to `GET /1`.
  Returns the winning response body. On failure, returns `"left"`.
  """
  @spec scenario1(String.t()) :: String.t()
  def scenario1(base_url) when is_binary(base_url) do
    Logger.info("Scenario 1", pid: self())
    url = join_url(base_url, "/1")
    race([url, url])
  end

  @doc """
  Scenario 2: race two concurrent `GET /2` where the server interrupts one connection
  once both are open. Same race semantics as scenario 1.
  """
  @spec scenario2(String.t()) :: String.t()
  def scenario2(base_url) when is_binary(base_url) do
    Logger.info("Scenario 2", pid: self())
    url = join_url(base_url, "/2")
    race([url, url])
  end

  @doc """
  Scenario 3: race 10_000 concurrent `GET /3`. The server returns
  the answer only after all connections are open; each racer uses its own socket.
  """
  @spec scenario3(String.t()) :: String.t()
  def scenario3(base_url) when is_binary(base_url) do
    Logger.info("Scenario 3", pid: self())
    url = join_url(base_url, "/3")
    scenario_3_racers = 10_000

    url
    |> List.duplicate(scenario_3_racers)
    |> race(600_000)
  end

  @doc """
  Scenario 4: race two `GET /4` where one racer uses a 1 second read budget so it
  fails and cancels; the server then completes the other with the answer.
  """
  @spec scenario4(String.t()) :: String.t()
  def scenario4(base_url) when is_binary(base_url) do
    Logger.info("Scenario 4", pid: self())
    url = join_url(base_url, "/4")

    race([{url, recv_timeout_ms: 1_000}, url])
  end

  @doc """
  Scenario 5: race two `GET /5` where the first response can be HTTP 500; non-200
  completions are ignored until a 200 arrives.
  """
  @spec scenario5(String.t()) :: String.t()
  def scenario5(base_url) when is_binary(base_url) do
    Logger.info("Scenario 5", pid: self())
    url = join_url(base_url, "/5")
    race([url, url])
  end

  @doc """
  Scenario 6: race three concurrent `GET /6` (first may be 500; non-200 ignored).
  """
  @spec scenario6(String.t()) :: String.t()
  def scenario6(base_url) when is_binary(base_url) do
    Logger.info("Scenario 6", pid: self())
    url = join_url(base_url, "/6")

    race([url, url, url])
  end

  @doc """
  Scenario 7: hedge a request by starting one `GET /7`, waiting at least 3
  seconds, and then starting a second request to the same endpoint.
  """
  @spec scenario7(String.t()) :: String.t()
  def scenario7(base_url) when is_binary(base_url) do
    Logger.info("Scenario 7", pid: self())
    url = join_url(base_url, "/7")

    t1 = Task.async(fn -> http_get_exclusive(url) end)
    Process.sleep(3_000)
    t2 = Task.async(fn -> http_get_exclusive(url) end)

    try do
      await_winner([t1, t2], System.monotonic_time(:millisecond) + 120_000)
    after
      Task.shutdown(t1, :brutal_kill)
      Task.shutdown(t2, :brutal_kill)
    end
  end

  @doc """
  Scenario 8: race two resource flows. Each flow opens a resource, uses it, and
  closes it even when the use request loses with a non-2xx response.
  """
  @spec scenario8(String.t()) :: String.t()
  def scenario8(base_url) when is_binary(base_url) do
    Logger.info("Scenario 8", pid: self())
    url = join_url(base_url, "/8")

    flow =
      fn ->
        with {:ok, %{status: status, body: id}} when status in 200..299 <-
               http_get_response_exclusive("#{url}?open") do
          try do
            case http_get_response_exclusive("#{url}?use=#{URI.encode_www_form(id)}") do
              {:ok, %{status: use_status, body: body}} when use_status in 200..299 ->
                {:ok, body}

              {:ok, %{}} ->
                {:error, :status}

              {:error, reason} ->
                {:error, reason}
            end
          after
            http_get_response_exclusive("#{url}?close=#{URI.encode_www_form(id)}")
          end
        else
          {:ok, %{}} -> {:error, :status}
          {:error, reason} -> {:error, reason}
        end
      end

    race([flow, flow])
  end

  @doc """
  Scenario 9: start 10 concurrent `GET /9` requests and concatenate the successful
  response bodies in completion order (the number of successes isn't fixed).
  """
  @spec scenario9(String.t()) :: String.t()
  def scenario9(base_url) when is_binary(base_url) do
    Logger.info("Scenario 9", pid: self())
    url = join_url(base_url, "/9")

    tasks =
      for _ <- 1..10 do
        Task.async(fn -> http_get_response_exclusive(url) end)
      end

    deadline_ms = System.monotonic_time(:millisecond) + 120_000

    collect_successful_bodies =
      fn
        _collect, [], _deadline_ms, bodies, _success_count ->
          Enum.join(Enum.reverse(bodies))

        collect, tasks, deadline_ms, bodies, success_count ->
          now = System.monotonic_time(:millisecond)

          if now > deadline_ms do
            "left"
          else
            receive do
              {ref, result} ->
                case pop_task_by_ref(tasks, ref) do
                  {nil, _remaining} ->
                    collect.(collect, tasks, deadline_ms, bodies, success_count)

                  {_task, remaining} ->
                    Process.demonitor(ref, [:flush])

                    case result do
                      {:ok, %{status: status, body: body}} when status in 200..299 ->
                        collect.(
                          collect,
                          remaining,
                          deadline_ms,
                          [body | bodies],
                          success_count + 1
                        )

                      _ ->
                        collect.(collect, remaining, deadline_ms, bodies, success_count)
                    end
                end

              {:DOWN, ref, :process, _pid, _reason} ->
                case pop_task_by_ref(tasks, ref) do
                  {nil, _remaining} ->
                    collect.(collect, tasks, deadline_ms, bodies, success_count)

                  {_task, remaining} ->
                    collect.(collect, remaining, deadline_ms, bodies, success_count)
                end
            after
              min(max(deadline_ms - now, 1), 1_000) ->
                collect.(collect, tasks, deadline_ms, bodies, success_count)
            end
          end
      end

    try do
      collect_successful_bodies.(collect_successful_bodies, tasks, deadline_ms, [], 0)
    after
      Enum.each(tasks, &Task.shutdown(&1, :brutal_kill))
    end
  end

  @doc """
  Scenario 10: keep a CPU-heavy task busy while a blocker request is open, report
  process load once per second, and stop the CPU task when the blocker closes.
  """
  @spec scenario10(String.t()) :: String.t()
  def scenario10(base_url) when is_binary(base_url) do
    Logger.info("Scenario 10", pid: self())
    url = join_url(base_url, "/10")
    id = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)

    runtime_sample = fn ->
      {runtime_ms, _} = :erlang.statistics(:runtime)
      {wall_ms, _} = :erlang.statistics(:wall_clock)
      {runtime_ms, wall_ms}
    end

    current_process_load = fn {previous_runtime_ms, previous_wall_ms} ->
      {runtime_ms, wall_ms} = runtime_sample.()
      runtime_delta = max(runtime_ms - previous_runtime_ms, 0)
      wall_delta = max(wall_ms - previous_wall_ms, 1)
      load = runtime_delta / wall_delta
      {load |> max(0.0) |> min(1.0), {runtime_ms, wall_ms}}
    end

    format_load = fn load -> :erlang.float_to_binary(load, decimals: 3) end

    report_load_until_done =
      fn r, url, id, blocker, cpu_task, previous_sample ->
        Process.sleep(1_000)
        {load, sample} = current_process_load.(previous_sample)

        load =
          case Task.yield(blocker, 0) do
            nil ->
              max(load, 0.95)

            _ ->
              Task.shutdown(cpu_task, :brutal_kill)
              min(load, 0.05)
          end

        case http_get_response_exclusive("#{url}?#{id}=#{format_load.(load)}",
               recv_timeout_ms: 10_000
             ) do
          {:ok, %{status: status, body: body}} when status in 200..299 ->
            body

          {:ok, %{status: status}} when status in 300..399 ->
            r.(r, url, id, blocker, cpu_task, sample)

          {:ok, %{body: body}} ->
            "left: #{body}"

          {:error, reason} ->
            "left: #{inspect(reason)}"
        end
      end

    busy_loop = fn bl, bytes -> bl.(bl, :crypto.hash(:sha512, bytes)) end

    cpu_task =
      Task.async(fn -> busy_loop.(busy_loop, :crypto.strong_rand_bytes(512)) end)

    blocker =
      Task.async(fn -> http_get_response_exclusive("#{url}?#{id}", recv_timeout_ms: 30_000) end)

    try do
      report_load_until_done.(
        report_load_until_done,
        url,
        id,
        blocker,
        cpu_task,
        runtime_sample.()
      )
    after
      Task.shutdown(cpu_task, :brutal_kill)
      Task.shutdown(blocker, :brutal_kill)
    end
  end

  @doc """
  Scenario 11: race one request against a nested race of two requests, treating
  the nested all-failures case as a loser instead of crashing the outer race.
  """
  @spec scenario11(String.t()) :: String.t()
  def scenario11(base_url) when is_binary(base_url) do
    Logger.info("Scenario 11", pid: self())
    url = join_url(base_url, "/11")

    nested =
      Task.async(fn ->
        case race_result([url, url], 120_000) do
          {:ok, text} -> {:ok, text}
          {:error, _reason} -> {:error, :nested_lost}
        end
      end)

    single = Task.async(fn -> http_get_exclusive(url) end)

    try do
      await_winner([nested, single], System.monotonic_time(:millisecond) + 120_000)
    after
      Task.shutdown(nested, :brutal_kill)
      Task.shutdown(single, :brutal_kill)
    end
  end

  @doc """
  Scenario 12: race a racer that retries after the server's `Retry-After` delay with a plain
  `GET /12?<id>`. The retrying racer traps exits, so when the race shuts it down while it waits
  to retry, it stops waiting and makes `GET /12?release=<id>` in its `after` block before it
  exits. `Task.shutdown/2` waits for that, so `GET /12?after=<id>` is only made once the loser
  has stopped. Its response body is the result.
  """
  @spec scenario12(String.t()) :: String.t()
  def scenario12(base_url) when is_binary(base_url) do
    Logger.info("Scenario 12", pid: self())
    url = join_url(base_url, "/12")
    id = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)

    # GET over a socket owned by the calling process, so the connection closes when it exits.
    get = fn url ->
      uri = URI.parse(url)
      opts = [:binary, active: false, packet: :http_bin]

      with {:ok, sock} <- :gen_tcp.connect(to_charlist(uri.host), uri.port, opts, 10_000) do
        try do
          request = ["GET ", uri.path, "?", uri.query, " HTTP/1.1\r\nHost: ", uri.host]

          with :ok <- :gen_tcp.send(sock, [request, "\r\nConnection: close\r\n\r\n"]),
               {:ok, {:http_response, _, status, _}} <- :gen_tcp.recv(sock, 0),
               headers =
                 Stream.repeatedly(fn -> :gen_tcp.recv(sock, 0) end)
                 |> Enum.take_while(&match?({:ok, {:http_header, _, _, _, _}}, &1))
                 |> Map.new(fn {:ok, {:http_header, _, name, _, value}} ->
                   {name |> to_string() |> String.downcase(), value}
                 end),
               :ok <- :inet.setopts(sock, packet: :raw),
               length = String.to_integer(headers["content-length"] || "0"),
               {:ok, body} <- if(length == 0, do: {:ok, ""}, else: :gen_tcp.recv(sock, length)) do
            {:ok, status, headers, body}
          end
        after
          :gen_tcp.close(sock)
        end
      end
    end

    retry_until_ok = fn retry_until_ok ->
      case get.("#{url}?attempt=#{id}") do
        {:ok, 200, _headers, body} ->
          {:ok, body}

        {:ok, 503, %{"retry-after" => seconds}, _body} ->
          # The trapped shutdown signal from the race ends the wait.
          receive do
            {:EXIT, _from, reason} -> exit(reason)
          after
            String.to_integer(seconds) * 1_000 -> retry_until_ok.(retry_until_ok)
          end

        other ->
          {:error, other}
      end
    end

    retrying =
      Task.async(fn ->
        # Turn the race's shutdown signal into an `{:EXIT, _, _}` message, so this racer can
        # make its release request before it exits.
        Process.flag(:trap_exit, true)

        try do
          retry_until_ok.(retry_until_ok)
        after
          get.("#{url}?release=#{id}")
        end
      end)

    plain =
      Task.async(fn ->
        case get.("#{url}?#{id}") do
          {:ok, 200, _headers, body} -> {:ok, body}
          other -> {:error, other}
        end
      end)

    first_success = fn
      _first_success, [] ->
        {:error, :all_failed}

      first_success, tasks ->
        results = Task.yield_many(tasks, limit: 1, timeout: :infinity)

        case Enum.find(results, &match?({_task, {:ok, {:ok, _body}}}, &1)) do
          {_task, {:ok, {:ok, body}}} -> {:ok, body}
          nil -> first_success.(first_success, for({task, nil} <- results, do: task))
        end
    end

    try do
      first_success.(first_success, [retrying, plain])
    after
      # The retrying racer gets `{:EXIT, caller, :shutdown}`, and `Task.shutdown/2` waits for it
      # to make its release request and exit (killing it after 5s).
      Task.shutdown(retrying, 5_000)
      Task.shutdown(plain, :brutal_kill)
    end

    case get.("#{url}?after=#{id}") do
      {:ok, _status, _headers, body} -> body
      other -> "left: #{inspect(other)}"
    end
  end

  @doc """
  Scenario 13: make 200 `GET /13?<id>` requests, at most 10 at a time, with
  `Task.async_stream/3` and `max_concurrency: 10`, then `GET /13?result=<id>` is the result.
  """
  @spec scenario13(String.t()) :: String.t()
  def scenario13(base_url) when is_binary(base_url) do
    Logger.info("Scenario 13", pid: self())
    url = join_url(base_url, "/13")
    id = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)

    # GET over a socket owned by the calling process, so the connection closes when it exits.
    get = fn url ->
      uri = URI.parse(url)
      opts = [:binary, active: false, packet: :http_bin]

      with {:ok, sock} <- :gen_tcp.connect(to_charlist(uri.host), uri.port, opts, 10_000) do
        try do
          request = ["GET ", uri.path, "?", uri.query, " HTTP/1.1\r\nHost: ", uri.host]

          with :ok <- :gen_tcp.send(sock, [request, "\r\nConnection: close\r\n\r\n"]),
               {:ok, {:http_response, _, status, _}} <- :gen_tcp.recv(sock, 0),
               headers =
                 Stream.repeatedly(fn -> :gen_tcp.recv(sock, 0) end)
                 |> Enum.take_while(&match?({:ok, {:http_header, _, _, _, _}}, &1))
                 |> Map.new(fn {:ok, {:http_header, _, name, _, value}} ->
                   {name |> to_string() |> String.downcase(), value}
                 end),
               :ok <- :inet.setopts(sock, packet: :raw),
               length = String.to_integer(headers["content-length"] || "0"),
               {:ok, body} <- if(length == 0, do: {:ok, ""}, else: :gen_tcp.recv(sock, length)) do
            {:ok, status, body}
          end
        after
          :gen_tcp.close(sock)
        end
      end
    end

    # Each request runs in its own task; the next one starts as soon as one completes.
    1..200
    |> Task.async_stream(fn _ -> get.("#{url}?#{id}") end,
      max_concurrency: 10,
      ordered: false,
      timeout: :infinity
    )
    |> Stream.run()

    case get.("#{url}?result=#{id}") do
      {:ok, _status, body} -> body
      other -> "left: #{inspect(other)}"
    end
  end

  @doc """
  Scenario 14: request items 0 to 99 from `GET /14?<id>=<item>`, at most 10 at a time, with
  `Task.async_stream/3`. Each request has a 1 second timeout, and `on_timeout: :kill_task`
  kills a timed-out request's task, which closes its socket. The timed-out items are then
  requested again the same way until every item has a 200, and `GET /14?result=<id>` is the
  result.
  """
  @spec scenario14(String.t()) :: String.t()
  def scenario14(base_url) when is_binary(base_url) do
    Logger.info("Scenario 14", pid: self())
    url = join_url(base_url, "/14")
    id = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)

    # GET over a socket owned by the calling process, so the connection closes when it exits.
    get = fn url ->
      uri = URI.parse(url)
      opts = [:binary, active: false, packet: :http_bin]

      with {:ok, sock} <- :gen_tcp.connect(to_charlist(uri.host), uri.port, opts, 10_000) do
        try do
          request = ["GET ", uri.path, "?", uri.query, " HTTP/1.1\r\nHost: ", uri.host]

          with :ok <- :gen_tcp.send(sock, [request, "\r\nConnection: close\r\n\r\n"]),
               {:ok, {:http_response, _, status, _}} <- :gen_tcp.recv(sock, 0),
               headers =
                 Stream.repeatedly(fn -> :gen_tcp.recv(sock, 0) end)
                 |> Enum.take_while(&match?({:ok, {:http_header, _, _, _, _}}, &1))
                 |> Map.new(fn {:ok, {:http_header, _, name, _, value}} ->
                   {name |> to_string() |> String.downcase(), value}
                 end),
               :ok <- :inet.setopts(sock, packet: :raw),
               length = String.to_integer(headers["content-length"] || "0"),
               {:ok, body} <- if(length == 0, do: {:ok, ""}, else: :gen_tcp.recv(sock, length)) do
            {:ok, status, body}
          end
        after
          :gen_tcp.close(sock)
        end
      end
    end

    # Request the items, and then again the ones that didn't get a 200, until none are left.
    request_items = fn
      _request_items, [] ->
        :ok

      request_items, items ->
        items
        |> Task.async_stream(
          fn item ->
            case get.("#{url}?#{id}=#{item}") do
              {:ok, 200, _body} -> :ok
              _ -> {:retry, item}
            end
          end,
          max_concurrency: 10,
          ordered: false,
          timeout: 1_000,
          on_timeout: :kill_task,
          zip_input_on_exit: true
        )
        |> Enum.flat_map(fn
          {:ok, :ok} -> []
          {:ok, {:retry, item}} -> [item]
          {:exit, {item, _reason}} -> [item]
        end)
        |> then(&request_items.(request_items, &1))
    end

    request_items.(request_items, Enum.to_list(0..99))

    case get.("#{url}?result=#{id}") do
      {:ok, _status, body} -> body
      other -> "left: #{inspect(other)}"
    end
  end

  @doc """
  Scenario 15: make 5 concurrent `GET /15?<id>` requests that must all succeed. On the first
  failure, `Task.shutdown/2` kills the other tasks, which closes their sockets, and waits for
  them to exit. Then `GET /15?result=<id>` is the result.
  """
  @spec scenario15(String.t()) :: String.t()
  def scenario15(base_url) when is_binary(base_url) do
    Logger.info("Scenario 15", pid: self())
    url = join_url(base_url, "/15")
    id = Base.encode16(:crypto.strong_rand_bytes(16), case: :lower)

    # GET over a socket owned by the calling process, so the connection closes when it exits.
    get = fn url ->
      uri = URI.parse(url)
      opts = [:binary, active: false, packet: :http_bin]

      with {:ok, sock} <- :gen_tcp.connect(to_charlist(uri.host), uri.port, opts, 10_000) do
        try do
          request = ["GET ", uri.path, "?", uri.query, " HTTP/1.1\r\nHost: ", uri.host]

          with :ok <- :gen_tcp.send(sock, [request, "\r\nConnection: close\r\n\r\n"]),
               {:ok, {:http_response, _, status, _}} <- :gen_tcp.recv(sock, 0),
               headers =
                 Stream.repeatedly(fn -> :gen_tcp.recv(sock, 0) end)
                 |> Enum.take_while(&match?({:ok, {:http_header, _, _, _, _}}, &1))
                 |> Map.new(fn {:ok, {:http_header, _, name, _, value}} ->
                   {name |> to_string() |> String.downcase(), value}
                 end),
               :ok <- :inet.setopts(sock, packet: :raw),
               length = String.to_integer(headers["content-length"] || "0"),
               {:ok, body} <- if(length == 0, do: {:ok, ""}, else: :gen_tcp.recv(sock, length)) do
            {:ok, status, body}
          end
        after
          :gen_tcp.close(sock)
        end
      end
    end

    tasks =
      for _ <- 1..5 do
        Task.async(fn ->
          case get.("#{url}?#{id}") do
            {:ok, 200, body} -> {:ok, body}
            other -> {:error, other}
          end
        end)
      end

    # Wait for every task to succeed, or stop at the first failure.
    all_succeed = fn
      _all_succeed, [], bodies ->
        {:ok, bodies}

      all_succeed, tasks, bodies ->
        results = Task.yield_many(tasks, limit: 1, timeout: :infinity)

        case Enum.find(results, &match?({_task, {:ok, {:error, _}}}, &1)) do
          {_task, {:ok, {:error, reason}}} ->
            {:error, reason}

          nil ->
            done = for {_task, {:ok, {:ok, body}}} <- results, do: body
            all_succeed.(all_succeed, for({task, nil} <- results, do: task), done ++ bodies)
        end
    end

    try do
      all_succeed.(all_succeed, tasks, [])
    after
      # Kill the tasks that are still running and wait for them to exit.
      Enum.each(tasks, &Task.shutdown(&1, :brutal_kill))
    end

    case get.("#{url}?result=#{id}") do
      {:ok, _status, body} -> body
      other -> "left: #{inspect(other)}"
    end
  end
end

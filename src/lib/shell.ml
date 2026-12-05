open Eio.Std
open Cli

let src = Logs.Src.create "dotfiles.shell" ~doc:"Subprocess execution"

module Slog = (val Logs.src_log src : Logs.LOG)

let is_verbose = function Verbose -> true | Normal | Quiet -> false
let next_id = Atomic.make 0
let fresh_id () = Atomic.fetch_and_add next_id 1 + 1

module Limits = struct
  let tail = 4096
  let line = 64 * 1024
  let stdin_lines = 3
  let stdin_bytes = 200
end

let is_plain = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> true
  | '_' | '.' | '/' | '=' | ':' | '@' | '%' | '+' | '-' | ',' -> true
  | _ -> false

let quote arg =
  if arg <> "" && String.for_all is_plain arg then arg else Filename.quote arg

let cmd_string args = String.concat " " (List.map quote args)

let strip_cr l =
  if String.ends_with ~suffix:"\r" l then String.drop_last 1 l else l

let glyph : [ `Stdin | `Stdout | `Stderr ] -> string * Fmt.style = function
  | `Stdin -> ("<", `Faint)
  | `Stdout -> ("│", `Faint)
  | `Stderr -> ("!", `Fg `Yellow)

module Lines = struct
  type t = { pending : Buffer.t; max_line : int }

  let create ~max_line = { pending = Buffer.create 128; max_line }

  let feed t s ~emit =
    let rec go start =
      match String.index_from_opt s start '\n' with
      | Some i ->
          let piece = String.sub s start (i - start) in
          let line =
            if Buffer.length t.pending = 0 then piece
            else
              let line = Buffer.contents t.pending ^ piece in
              Buffer.clear t.pending;
              line
          in
          emit (strip_cr line);
          go (i + 1)
      | None -> Buffer.add_substring t.pending s start (String.length s - start)
    in
    go 0;
    if Buffer.length t.pending > t.max_line then (
      emit (Buffer.contents t.pending ^ "…");
      Buffer.clear t.pending)

  let flush t ~emit =
    if Buffer.length t.pending > 0 then (
      emit (strip_cr (Buffer.contents t.pending));
      Buffer.clear t.pending)
end

module Tail = struct
  type t = { buf : Buffer.t; mutable truncated : bool }

  let create () = { buf = Buffer.create 256; truncated = false }

  let add t s =
    Buffer.add_string t.buf s;
    if Buffer.length t.buf > 2 * Limits.tail then (
      let keep =
        Buffer.sub t.buf (Buffer.length t.buf - Limits.tail) Limits.tail
      in
      Buffer.clear t.buf;
      Buffer.add_string t.buf keep;
      t.truncated <- true)

  let lines t =
    let len = Buffer.length t.buf in
    let truncated = t.truncated || len > Limits.tail in
    let s =
      if len > Limits.tail then Buffer.sub t.buf (len - Limits.tail) Limits.tail
      else Buffer.contents t.buf
    in
    let s =
      match (truncated, String.index_opt s '\n') with
      | true, Some i -> String.drop_first (i + 1) s
      | _ -> s
    in
    let rec drop_blank = function "" :: tl -> drop_blank tl | l -> l in
    let lines =
      String.split_on_char '\n' s
      |> List.map strip_cr |> List.rev |> drop_blank |> List.rev
    in
    if lines = [] then [] else if truncated then "…" :: lines else lines

  let to_message = function
    | None -> ""
    | Some t -> (
        match lines t with
        | [] -> ""
        | lines ->
            let glyph, _ = glyph `Stderr in
            "\nstderr:\n"
            ^ String.concat "\n" (List.map (fun l -> glyph ^ " " ^ l) lines))
end

type cmd = {
  id : int;
  tags : Logs.Tag.set;
  args : string list;
  verbose : bool;
  passthrough : bool;
  tail : Tail.t option;
  counter : Mtime_clock.counter;
}

let line_logger cmd ~stream =
  let glyph, style = glyph stream in
  fun line ->
    Slog.debug (fun m ->
        m ~tags:cmd.tags "[%d] %a" cmd.id
          (Fmt.styled style Fmt.string)
          (glyph ^ " " ^ line))

let tee ?user ?log ?tail () =
  let log =
    Option.map (fun emit -> (emit, Lines.create ~max_line:Limits.line)) log
  in
  let feed cs =
    if Option.is_some tail || Option.is_some log then (
      let s = Cstruct.to_string cs in
      Option.iter (fun t -> Tail.add t s) tail;
      Option.iter (fun (emit, lines) -> Lines.feed lines s ~emit) log)
  in
  let module Sink = struct
    type t = unit

    let single_write () bufs =
      List.iter feed bufs;
      Option.iter (fun sink -> Eio.Flow.write sink bufs) user;
      Cstruct.lenv bufs

    let copy () ~src =
      Eio.Flow.Pi.simple_copy ~single_write () ~src;
      Option.iter (fun (emit, lines) -> Lines.flush lines ~emit) log
  end in
  Eio.Resource.T ((), Eio.Flow.Pi.sink (module Sink))

let out_sink cmd ~verbose ~stream ?user ?tail () =
  match (user, verbose, tail) with
  | Some sink, false, None -> (sink :> Eio.Flow.sink_ty Eio.Resource.t)
  | _ ->
      let log = if verbose then Some (line_logger cmd ~stream) else None in
      (tee ?user ?log ?tail () :> Eio.Flow.sink_ty Eio.Resource.t)

let stdin_logger cmd =
  let emit = line_logger cmd ~stream:`Stdin in
  let head = Buffer.create Limits.stdin_bytes in
  let total = ref 0 in
  let finished = ref false in
  let feed cs =
    let len = Cstruct.length cs in
    let room = Limits.stdin_bytes - Buffer.length head in
    total := !total + len;
    if room > 0 then
      Buffer.add_string head
        (Cstruct.to_string (Cstruct.sub cs 0 (min len room)))
  in
  let finish how =
    if not !finished then (
      finished := true;
      let lines =
        String.split_on_char '\n' (Buffer.contents head) |> List.map strip_cr
      in
      let lines =
        match List.rev lines with "" :: tl -> List.rev tl | _ -> lines
      in
      List.iteri (fun i line -> if i < Limits.stdin_lines then emit line) lines;
      if !total > Limits.stdin_bytes || List.length lines > Limits.stdin_lines
      then
        let detail =
          match how with
          | `Eof -> Printf.sprintf ", %d bytes total" !total
          | `Early -> Printf.sprintf ", %d bytes read" !total
          | `Preview -> ""
        in
        emit (Printf.sprintf "… (stdin truncated%s)" detail))
  in
  (feed, finish)

let in_source cmd user =
  match user with
  | None -> (None, ignore)
  | Some src when not cmd.verbose ->
      (Some (src :> Eio.Flow.source_ty Eio.Resource.t), ignore)
  | Some src ->
      let feed, finish = stdin_logger cmd in
      let module Src = struct
        type t = unit

        let read_methods = []

        let single_read () buf =
          match Eio.Flow.single_read src buf with
          | n ->
              feed (Cstruct.sub buf 0 n);
              n
          | exception End_of_file ->
              finish `Eof;
              raise End_of_file
      end in
      ( Some
          (Eio.Resource.T ((), Eio.Flow.Pi.source (module Src))
            :> Eio.Flow.source_ty Eio.Resource.t),
        fun () -> finish `Early )

let preview_stdin cmd = function
  | Some src when cmd.verbose ->
      let feed, finish = stdin_logger cmd in
      let buf = Cstruct.create (Limits.stdin_bytes + 1) in
      (match Eio.Flow.single_read src buf with
      | n -> feed (Cstruct.sub buf 0 n)
      | exception End_of_file -> ());
      finish `Preview
  | _ -> ()

let succeeded ~is_success = function
  | `Exited code -> is_success code
  | `Signaled _ -> false

let pp_status ppf = function
  | `Exited code -> Fmt.pf ppf "exit %d" code
  | `Signaled _ as status -> Eio.Process.pp_status ppf status

let start ~dry_run ~verbose ~tty ~keep_tail args =
  let id = fresh_id () in
  let tags = Log.caller_tags ~skip:[ __FILE__ ] () in
  let passthrough = tty && verbose in
  Slog.info (fun m ->
      m ~tags "[%d] %s %s" id
        (if dry_run then "~ (dry-run)" else "$")
        (cmd_string args));
  {
    id;
    tags;
    args;
    verbose;
    passthrough;
    tail =
      (if keep_tail && not passthrough then Some (Tail.create ()) else None);
    counter = Mtime_clock.counter ();
  }

let dir_path ((dir, path) : [> Eio.Fs.dir_ty ] Eio.Path.t) :
    Eio.Fs.dir_ty Eio.Path.t =
  ((dir :> Eio.Fs.dir_ty Eio.Resource.t), path)

let spawn_child cmd ~sw ~log_stdout ?cwd ?stdin ?stdout ?stderr ?env ?executable
    process_mgr =
  let cwd = Option.map dir_path cwd in
  if cmd.passthrough then
    ( Eio.Process.spawn ?cwd ?stdin ?stdout ?stderr ?env ?executable ~sw
        process_mgr cmd.args,
      ignore )
  else
    let stdin, stdin_done = in_source cmd stdin in
    ( Eio.Process.spawn ?cwd ?stdin
        ~stdout:
          (out_sink cmd
             ~verbose:(cmd.verbose && log_stdout)
             ~stream:`Stdout ?user:stdout ())
        ~stderr:
          (out_sink cmd ~verbose:cmd.verbose ~stream:`Stderr ?user:stderr
             ?tail:cmd.tail ())
        ?env ?executable ~sw process_mgr cmd.args,
      stdin_done )

let finish cmd ~is_success ~stdin_done status =
  stdin_done ();
  let elapsed = Mtime_clock.count cmd.counter in
  if succeeded ~is_success status then
    Slog.info (fun m ->
        m ~tags:cmd.tags "[%d] %a %a" cmd.id
          (Fmt.styled (`Fg `Green) Fmt.string)
          "✓" Mtime.Span.pp elapsed)
  else (
    Slog.warn (fun m ->
        m ~tags:cmd.tags "[%d] %a %a after %a" cmd.id
          (Fmt.styled (`Fg `Red) Fmt.string)
          "✗" pp_status status Mtime.Span.pp elapsed);
    raise
      (Eio.Exn.add_context
         (Eio.Process.err (Eio.Process.Child_error status))
         "running command: %s%s" (cmd_string cmd.args)
         (Tail.to_message cmd.tail)))

let reraise cmd (ex, bt) =
  match ex with
  | Eio.Io _ ->
      Eio.Exn.reraise_with_context ex bt "running command: %s"
        (cmd_string cmd.args)
  | _ -> Printexc.raise_with_backtrace ex bt

let lines buf = Eio.Buf_read.lines buf |> List.of_seq

let spawn ?cwd ?stdin ?stdout ?stderr ?env ?executable ?(tty = false)
    ~copts:{ Cli.dry_run; Cli.verbosity } ~sw process_mgr args =
  let verbose = is_verbose verbosity in
  let cmd = start ~dry_run ~verbose ~tty ~keep_tail:false args in
  if dry_run then (
    preview_stdin cmd stdin;
    None)
  else
    Some
      (fst
         (spawn_child cmd ~sw ~log_stdout:true ?cwd ?stdin ?stdout ?stderr ?env
            ?executable process_mgr))

let run ?cwd ?stdin ?stdout ?stderr ?(is_success = Int.equal 0) ?env ?executable
    ?(tty = false) ~copts:{ Cli.dry_run; Cli.verbosity } process_mgr args =
  let verbose = is_verbose verbosity in
  let cmd = start ~dry_run ~verbose ~tty ~keep_tail:true args in
  if dry_run then preview_stdin cmd stdin
  else
    let status, stdin_done =
      Switch.run @@ fun sw ->
      let child, stdin_done =
        spawn_child cmd ~sw ~log_stdout:true ?cwd ?stdin ?stdout ?stderr ?env
          ?executable process_mgr
      in
      (Eio.Process.await child, stdin_done)
    in
    finish cmd ~is_success ~stdin_done status

let parse_out ?cwd ?stdin ?stderr ?(is_success = Int.equal 0) ?env ?executable
    ?(tty = false) ~copts:{ Cli.verbosity; _ } process_mgr parser args =
  let verbose = is_verbose verbosity in
  let cmd = start ~dry_run:false ~verbose ~tty ~keep_tail:true args in
  let parsed, status, stdin_done =
    Switch.run @@ fun sw ->
    let r, w = Eio.Process.pipe process_mgr ~sw in
    let child, stdin_done =
      spawn_child cmd ~sw ~log_stdout:false ?cwd ?stdin ~stdout:w ?stderr ?env
        ?executable process_mgr
    in
    Eio.Flow.close w;
    let parsed =
      match Eio.Buf_read.parse_exn parser r ~max_size:max_int with
      | v -> Ok v
      | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
      | exception ex -> Error (ex, Printexc.get_raw_backtrace ())
    in
    Eio.Flow.close r;
    (parsed, Eio.Process.await child, stdin_done)
  in
  finish cmd ~is_success ~stdin_done status;
  match parsed with Ok v -> v | Error err -> reraise cmd err

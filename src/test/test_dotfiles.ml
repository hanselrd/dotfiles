open Dotfiles

let render = Nix.Value.to_string

let test_int () =
  Alcotest.(check string) "integer" "42" (render (Nix.Value.Int 42))

let test_float () =
  Alcotest.(check string) "float" "1.500000" (render (Nix.Value.Float 1.5))

let test_bool () =
  Alcotest.(check string) "boolean" "true" (render (Nix.Value.Bool true))

let test_string () =
  Alcotest.(check string)
    "string is quoted" "\"hello\""
    (render (Nix.Value.String "hello"))

let test_null () = Alcotest.(check string) "null" "null" (render Nix.Value.Null)

let test_list () =
  let value =
    Nix.Value.List [ Nix.Value.Int 1; Nix.Value.String "two"; Nix.Value.Null ]
  in
  Alcotest.(check string) "list" "[ 1 \"two\" null ]" (render value)

let test_attrset () =
  let value =
    Nix.Value.AttrSet
      [
        { Nix.Value.name = "answer"; value = Nix.Value.Int 42 };
        { name = "enabled"; value = Nix.Value.Bool true };
      ]
  in
  Alcotest.(check string)
    "attributes preserve order" "{ answer = 42; enabled = true; }"
    (render value)

let normal = { Cli.dry_run = false; verbosity = Cli.Normal }
let verbose = { Cli.dry_run = false; verbosity = Cli.Verbose }
let dry_run = { Cli.dry_run = true; verbosity = Cli.Normal }
let contains ~sub s = String.includes ~affix:sub s

let restoring_logs f =
  let reporter = Logs.reporter () and level = Logs.level () in
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter reporter;
      Logs.set_level level)
    f

let with_env f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10.0 @@ fun () ->
  f env (Eio.Stdenv.process_mgr env)

let test_run_drains_large_output () =
  with_env @@ fun _ process_mgr ->
  Shell.run ~copts:normal process_mgr [ "head"; "-c"; "1000000"; "/dev/zero" ]

let test_run_drains_large_stderr_verbose () =
  with_env @@ fun _ process_mgr ->
  Shell.run ~copts:verbose process_mgr
    [ "sh"; "-c"; "head -c 300000 /dev/zero | tr '\\0' x >&2" ];
  Shell.run ~copts:verbose process_mgr
    [ "sh"; "-c"; "yes line | head -n 100000 >&2" ]

let test_run_stdout_sink () =
  List.iter
    (fun (name, copts) ->
      with_env @@ fun _ process_mgr ->
      let buf = Buffer.create 16 in
      Shell.run ~copts process_mgr ~stdout:(Eio.Flow.buffer_sink buf)
        [ "head"; "-c"; "100000"; "/dev/zero" ];
      Alcotest.(check int) name 100000 (Buffer.length buf))
    [ ("normal", normal); ("verbose", verbose) ]

let test_run_failure_has_stderr () =
  with_env @@ fun _ process_mgr ->
  match
    Shell.run ~copts:normal process_mgr [ "sh"; "-c"; "echo boom >&2; exit 3" ]
  with
  | () -> Alcotest.fail "expected the command to fail"
  | exception (Eio.Io _ as ex) ->
      let msg = Fmt.str "%a" Eio.Exn.pp ex in
      Alcotest.(check bool)
        ("mentions boom: " ^ msg) true (contains ~sub:"boom" msg)

let test_run_is_success () =
  with_env @@ fun _ process_mgr ->
  Shell.run ~copts:normal process_mgr
    ~is_success:(fun code -> code = 3)
    [ "sh"; "-c"; "exit 3" ]

let test_parse_out () =
  with_env @@ fun _ process_mgr ->
  Alcotest.(check string)
    "stdout" "hi"
    (Shell.parse_out ~copts:normal process_mgr Eio.Buf_read.line
       [ "echo"; "hi" ]);
  Alcotest.(check (list string))
    "lines" [ "a"; "b" ]
    (Shell.parse_out ~copts:verbose process_mgr Shell.lines
       [ "printf"; "a\\nb\\n" ]);
  Alcotest.(check string)
    "stdin" "x"
    (Shell.parse_out ~copts:normal process_mgr
       ~stdin:(Eio.Flow.string_source "x\n")
       Eio.Buf_read.line [ "cat" ])

let test_parse_out_failure_wins_over_parse_error () =
  with_env @@ fun _ process_mgr ->
  match
    Shell.parse_out ~copts:normal process_mgr Eio.Buf_read.line
      [ "sh"; "-c"; "echo nope >&2; exit 1" ]
  with
  | _ -> Alcotest.fail "expected the command to fail"
  | exception (Eio.Io _ as ex) ->
      let msg = Fmt.str "%a" Eio.Exn.pp ex in
      Alcotest.(check bool)
        ("mentions nope: " ^ msg) true (contains ~sub:"nope" msg)

let test_stdin_reaches_child () =
  List.iter
    (fun (name, copts) ->
      with_env @@ fun _ process_mgr ->
      let input = String.concat "\n" (List.init 500 string_of_int) ^ "\n" in
      let buf = Buffer.create 16 in
      Shell.run ~copts process_mgr
        ~stdin:(Eio.Flow.string_source input)
        ~stdout:(Eio.Flow.buffer_sink buf) [ "cat" ];
      Alcotest.(check string) name input (Buffer.contents buf);
      Alcotest.(check string)
        (name ^ " parse_out") "x"
        (Shell.parse_out ~copts process_mgr
           ~stdin:(Eio.Flow.string_source "x\n")
           Eio.Buf_read.line [ "cat" ]))
    [ ("normal", normal); ("verbose", verbose) ]

let capture_logs f =
  let buf = Buffer.create 256 in
  let ppf = Format.formatter_of_buffer buf in
  let report _src _level ~over k msgf =
    msgf @@ fun ?header:_ ?tags:_ fmt ->
    Format.kfprintf
      (fun _ ->
        over ();
        k ())
      ppf
      ("@[" ^^ fmt ^^ "@]@.")
  in
  restoring_logs (fun () ->
      Logs.set_reporter { Logs.report };
      Logs.set_level (Some Logs.Debug);
      f ());
  Buffer.contents buf

let logged_stdin ~dry_run input =
  capture_logs @@ fun () ->
  with_env @@ fun _ process_mgr ->
  Shell.run
    ~copts:{ Cli.dry_run; verbosity = Cli.Verbose }
    process_mgr
    ~stdin:(Eio.Flow.string_source input)
    [ "cat" ]

let test_stdin_truncation_is_marked () =
  let check name ~logged ~contains:yes ~absent:no =
    let check_all expected verb =
      List.iter (fun sub ->
          Alcotest.(check bool)
            (Printf.sprintf "%s: %s %s" name verb sub)
            expected (contains ~sub logged))
    in
    check_all true "has" yes;
    check_all false "lacks" no
  in
  let many = String.concat "\n" (List.init 60 (Printf.sprintf "line %d")) in
  let total =
    Printf.sprintf "(stdin truncated, %d bytes total)" (String.length many)
  in
  check "run, many lines"
    ~logged:(logged_stdin ~dry_run:false many)
    ~contains:[ "< line 0"; "< line 2"; total ]
    ~absent:[ "< line 3" ];
  check "dry-run, many lines"
    ~logged:(logged_stdin ~dry_run:true many)
    ~contains:[ "< line 0"; "< line 2"; "(stdin truncated)" ]
    ~absent:[ "< line 3"; "bytes" ];
  let long = String.make 1000 'a' in
  List.iter
    (fun dry_run ->
      let logged = logged_stdin ~dry_run long in
      check "long line" ~logged
        ~contains:
          [
            "< " ^ String.make 200 'a';
            (if dry_run then "(stdin truncated)"
             else "(stdin truncated, 1000 bytes total)");
          ]
        ~absent:[ "< " ^ String.make 201 'a' ])
    [ false; true ];
  List.iter
    (fun dry_run ->
      check "short"
        ~logged:(logged_stdin ~dry_run "3")
        ~contains:[ "< 3" ] ~absent:[ "truncated" ];
      check "exactly the logged lines"
        ~logged:(logged_stdin ~dry_run "a\nb\nc\n")
        ~contains:[ "< a"; "< b"; "< c" ] ~absent:[ "truncated" ])
    [ false; true ]

let test_stream_glyphs () =
  let logged =
    capture_logs @@ fun () ->
    with_env @@ fun _ process_mgr ->
    Shell.run ~copts:verbose process_mgr
      [ "sh"; "-c"; "echo to-out; echo to-err >&2" ]
  in
  Alcotest.(check bool) "stdout" true (contains ~sub:"│ to-out" logged);
  Alcotest.(check bool) "stderr" true (contains ~sub:"! to-err" logged);
  Alcotest.(check bool)
    "stderr has no stdout glyph" false
    (contains ~sub:"│ to-err" logged)

let with_header_log f =
  let buf = Buffer.create 256 in
  restoring_logs (fun () ->
      with_env (fun env process_mgr ->
          Log.setup ~level:Logs.Debug ~name:"testexe" (Eio.Flow.buffer_sink buf);
          f env process_mgr));
  Buffer.contents buf

let test_log_header_has_domain () =
  let output ~in_other_domain =
    with_header_log (fun env _ ->
        let log () = Logs.info (fun m -> m "hello") in
        if in_other_domain then
          Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) log
        else log ())
  in
  let main = output ~in_other_domain:false in
  Alcotest.(check bool)
    ("main domain is d00: " ^ main)
    true
    (contains ~sub:"(d00)" main && contains ~sub:"hello" main);
  let other = output ~in_other_domain:true in
  Alcotest.(check bool)
    ("other domain is not d00: " ^ other)
    true
    ((not (contains ~sub:"(d00)" other)) && contains ~sub:"hello" other)

let log_from_named_function () =
  Logs.info (fun m -> m "direct");
  ()

let test_log_header_names_exe_and_caller () =
  let out = with_header_log (fun _ _ -> log_from_named_function ()) in
  Alcotest.(check bool)
    ("exe and domain: " ^ out) true
    (contains ~sub:"testexe(d00)" out);
  Alcotest.(check bool)
    ("caller file and line: " ^ out)
    true
    (contains ~sub:"test/test_dotfiles.ml:" out);
  Alcotest.(check bool)
    "no module mangling" false
    (contains ~sub:"Dune__exe" out)

let test_shell_log_header_names_caller () =
  let run_it process_mgr =
    Shell.run ~copts:verbose process_mgr
      [ "sh"; "-c"; "echo to-out; echo to-err >&2" ];
    ()
  in
  let out = with_header_log (fun _ process_mgr -> run_it process_mgr) in
  let lines = String.split_on_char '\n' out in
  let shell_lines = List.filter (contains ~sub:"] ") lines in
  Alcotest.(check int)
    "start, stdout, stderr and finish lines" 4 (List.length shell_lines);
  List.iter
    (fun l ->
      Alcotest.(check bool)
        ("caller on start, output and finish lines: " ^ l)
        true
        (contains ~sub:"test/test_dotfiles.ml:" l);
      Alcotest.(check bool)
        ("not attributed to shell.ml: " ^ l)
        false
        (contains ~sub:"shell.ml" l))
    shell_lines

let test_shell_log_header_in_fiber () =
  let out =
    with_header_log (fun _ process_mgr ->
        Eio.Fiber.both
          (fun () ->
            Shell.run ~copts:normal process_mgr [ "true" ];
            ())
          (fun () -> ()))
  in
  Alcotest.(check bool)
    ("attributed to the caller across Fiber.both: " ^ out)
    true
    (contains ~sub:"test/test_dotfiles.ml:" out
    && not (contains ~sub:"shell.ml" out))

let test_dry_run_verbose_stdin () =
  with_env @@ fun _ process_mgr ->
  let copts = { Cli.dry_run = true; verbosity = Cli.Verbose } in
  Shell.run ~copts process_mgr ~stdin:(Eio.Flow.string_source "") [ "false" ]

let test_dry_run () =
  with_env @@ fun _ process_mgr ->
  let path = Filename.temp_file "dotfiles-test" "" in
  Sys.remove path;
  Shell.run ~copts:dry_run process_mgr [ "touch"; path ];
  Alcotest.(check bool) "run did not run" false (Sys.file_exists path);
  Eio.Switch.run (fun sw ->
      Alcotest.(check bool)
        "spawn did not run" true
        (Option.is_none
           (Shell.spawn ~copts:dry_run ~sw process_mgr [ "touch"; path ])));
  Alcotest.(check bool) "spawn did not run" false (Sys.file_exists path);
  Alcotest.(check string)
    "parse_out ran" "hi"
    (Shell.parse_out ~copts:dry_run process_mgr Eio.Buf_read.line
       [ "echo"; "hi" ])

let test_spawn_returns_immediately () =
  with_env @@ fun env process_mgr ->
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let start = Eio.Time.now clock in
  let child =
    Option.get (Shell.spawn ~copts:normal ~sw process_mgr [ "sleep"; "2" ])
  in
  let elapsed = Eio.Time.now clock -. start in
  Eio.Process.signal child Sys.sigkill;
  Alcotest.(check bool)
    (Printf.sprintf "spawn took %fs" elapsed)
    true (elapsed < 0.5)

let () =
  Alcotest.run "dotfiles"
    [
      ( "Nix.Value.to_string",
        [
          Alcotest.test_case "integer" `Quick test_int;
          Alcotest.test_case "float" `Quick test_float;
          Alcotest.test_case "boolean" `Quick test_bool;
          Alcotest.test_case "string" `Quick test_string;
          Alcotest.test_case "null" `Quick test_null;
          Alcotest.test_case "list" `Quick test_list;
          Alcotest.test_case "attribute set" `Quick test_attrset;
        ] );
      ( "Shell",
        [
          Alcotest.test_case "run drains large output" `Quick
            test_run_drains_large_output;
          Alcotest.test_case "run drains large stderr when verbose" `Quick
            test_run_drains_large_stderr_verbose;
          Alcotest.test_case "run passes stdout to the caller's sink" `Quick
            test_run_stdout_sink;
          Alcotest.test_case "run failure carries stderr" `Quick
            test_run_failure_has_stderr;
          Alcotest.test_case "run honours is_success" `Quick test_run_is_success;
          Alcotest.test_case "parse_out" `Quick test_parse_out;
          Alcotest.test_case "parse_out reports the failed command" `Quick
            test_parse_out_failure_wins_over_parse_error;
          Alcotest.test_case "stdin reaches the child" `Quick
            test_stdin_reaches_child;
          Alcotest.test_case "truncated stdin is marked in the log" `Quick
            test_stdin_truncation_is_marked;
          Alcotest.test_case "stdout and stderr use different glyphs" `Quick
            test_stream_glyphs;
          Alcotest.test_case "log header carries the domain id" `Quick
            test_log_header_has_domain;
          Alcotest.test_case "log header names exe and caller" `Quick
            test_log_header_names_exe_and_caller;
          Alcotest.test_case "shell log header names the caller" `Quick
            test_shell_log_header_names_caller;
          Alcotest.test_case "shell log header from a fiber" `Quick
            test_shell_log_header_in_fiber;
          Alcotest.test_case "dry run with verbose stdin" `Quick
            test_dry_run_verbose_stdin;
          Alcotest.test_case "dry run" `Quick test_dry_run;
          Alcotest.test_case "spawn returns immediately" `Quick
            test_spawn_returns_immediately;
        ] );
    ]

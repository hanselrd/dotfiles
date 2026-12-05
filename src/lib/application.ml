open Eio.Std
open Cmdliner
open Cmdliner.Term.Syntax

let level_of_verbosity = function
  | Cli.Quiet -> Logs.Warning
  | Cli.Normal -> Logs.Info
  | Cli.Verbose -> Logs.Debug

let guarded name domain_count f pool env ((copts : Cli.copts), args) =
  Logs.set_level (Some (level_of_verbosity copts.verbosity));
  Logs.debug (fun m -> m "APP= %s with domain(s)= %d" name domain_count);
  match f pool env (copts, args) with
  | () -> Cmd.Exit.ok
  | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
  | exception ex ->
      let bt = Printexc.get_raw_backtrace () in
      Logs.err (fun m -> m "%a" Fmt.lines (Printexc.to_string ex));
      if copts.verbosity = Cli.Verbose then
        Logs.err (fun m ->
            m "%a" Fmt.lines (Printexc.raw_backtrace_to_string bt));
      Cmd.Exit.some_error

let run ?cmd ?doc name f =
  Random.self_init ();

  Eio_main.run @@ fun env ->
  let stderr = Eio.Stdenv.stderr env in
  Log.setup ~name stderr;

  Switch.run @@ fun sw ->
  let domain_count = Domain.recommended_domain_count () in

  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let pool = Eio.Executor_pool.create ~sw ~domain_count domain_mgr in
  let version = Build.version () in
  let info = Cmd.info name ?doc ~version in
  let f = guarded name domain_count f pool env in

  let cmd =
    match cmd with
    | None ->
        Cmd.make info
        @@ let+ copts = Cli.copts_term in
           f (copts, None)
    | Some (`RootCmd cmd) ->
        let cmd = cmd env in
        Cmd.make info
        @@ let+ copts = Cli.copts_term and+ args = cmd in
           f (copts, Some args)
    | Some (`SubCmds cmds) ->
        let default =
          Term.(ret (const (fun _ -> `Help (`Pager, None)) $ Cli.copts_term))
        in
        Cmd.group info ~default
          (List.map
             (fun cmd ->
               let cmd, info = cmd env in
               Cmd.make info
               @@
               let+ copts = Cli.copts_term and+ args = cmd in
               f (copts, Some args))
             cmds)
  in
  if !Sys.interactive then () else exit (Cmd.eval' cmd)

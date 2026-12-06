type git_alias =
  | BareClone of { url : string }
  | Audit
  | Hydrate of { all : bool }
  | Maintenance of { aggressive : bool; fetch : bool }
[@@deriving show]

let task copts git_alias env =
  let process_mgr = Eio.Stdenv.process_mgr env in
  let stdout = Eio.Stdenv.stdout env in
  let stderr = Eio.Stdenv.stderr env in

  match git_alias with
  | BareClone { url } ->
      let directory = Filename.remove_extension (Filename.basename url) in
      Dotfiles.Shell.run ~copts process_mgr
        [
          "git";
          "clone";
          "--bare";
          "--filter=blob:none";
          url;
          Filename.concat directory ".git";
        ];
      Dotfiles.Shell.run ~copts process_mgr
        [
          "git";
          "-C";
          directory;
          "config";
          "remote.origin.fetch";
          "+refs/heads/*:refs/remotes/origin/*";
        ];
      Dotfiles.Shell.run ~copts process_mgr
        [ "git"; "-C"; directory; "fetch"; "origin" ];
      Dotfiles.Shell.run ~copts process_mgr
        [ "git"; "-C"; directory; "remote"; "set-head"; "origin"; "--auto" ]
  | Audit ->
      let report = Buffer.create 1024 in
      let sink = Eio.Flow.buffer_sink report in
      Buffer.add_string report "== layout ==\n";
      Dotfiles.Shell.run ~copts ~stdout:sink process_mgr
        [
          "git";
          "repo";
          "info";
          "layout.bare";
          "layout.shallow";
          "object.format";
          "references.format";
        ];
      Buffer.add_string report "\n== partial clone ==\n";
      Dotfiles.Shell.run ~copts ~stdout:sink
        ~is_success:(fun c -> c = 0 || c = 1)
        process_mgr
        [
          "git";
          "config";
          "--get-regexp";
          {|^remote\..*\.(promisor|partialclonefilter)$|};
        ];
      Buffer.add_string report "\n== worktrees ==\n";
      Dotfiles.Shell.run ~copts ~stdout:sink process_mgr
        [ "git"; "worktree"; "list" ];
      Buffer.add_string report "\n== objects ==\n";
      Dotfiles.Shell.run ~copts ~stdout:sink process_mgr
        [ "git"; "count-objects"; "--verbose"; "--human-readable" ];
      Buffer.add_string report "\n== structure ==\n";
      Dotfiles.Shell.run ~copts ~stdout:sink process_mgr
        [ "git"; "repo"; "structure" ];
      Eio.Flow.copy_string (Buffer.contents report) stdout
  | Hydrate { all } ->
      Dotfiles.Shell.run ~copts ~tty:true ~stdout ~stderr process_mgr
        [ "git"; "fetch"; "--all"; "--prune"; "--no-auto-gc" ];
      let promisors =
        Dotfiles.Shell.parse_out ~copts
          ~is_success:(fun c -> c = 0 || c = 1)
          process_mgr Dotfiles.Shell.lines
          [
            "git";
            "config";
            "--type=bool";
            "--get-regexp";
            {|^remote\..*\.promisor$|};
          ]
      in
      if List.exists (String.ends_with ~suffix:" true") promisors then
        Dotfiles.Shell.run ~copts ~tty:true ~stdout ~stderr process_mgr
          ([ "git"; "backfill" ] @ if all then [ "--all" ] else [])
  | Maintenance { aggressive; fetch } ->
      Dotfiles.Shell.run ~copts process_mgr [ "git"; "worktree"; "prune" ];
      if fetch then
        Dotfiles.Shell.run ~copts ~tty:true ~stdout ~stderr process_mgr
          [ "git"; "fetch"; "--all"; "--prune"; "--no-auto-gc" ];
      if aggressive then (
        Dotfiles.Shell.run ~copts process_mgr
          [
            "git";
            "reflog";
            "expire";
            "--expire=now";
            "--expire-unreachable=now";
            "--all";
          ];
        Dotfiles.Shell.run ~copts ~stdout ~stderr process_mgr
          [ "git"; "gc"; "--prune=now"; "--aggressive" ];
        Dotfiles.Shell.run ~copts process_mgr [ "git"; "fsck"; "--no-dangling" ])
      else (
        Dotfiles.Shell.run ~copts ~stdout ~stderr process_mgr
          [ "git"; "maintenance"; "run"; "--task=gc" ];
        Dotfiles.Shell.run ~copts process_mgr
          [ "git"; "fsck"; "--connectivity-only"; "--no-dangling" ])

let[@warning "-8"] main pool env (copts, Some git_alias) =
  Logs.debug (fun m -> m "git_alias= %s" (show_git_alias git_alias));
  Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () ->
      task copts git_alias env)

open Cmdliner
open Cmdliner.Term.Syntax

let bare_clone_cmd _ =
  let url =
    let doc = "Repository URL to clone" in
    Arg.(required & pos 0 (some string) None & info [] ~doc ~docv:"URL")
  in
  let doc = "Bare clone repository" in
  let info = Cmd.info "bare-clone" ~doc in
  ( (let+ url in
     BareClone { url }),
    info )

let audit_cmd _ =
  let doc = "Audit repository object database" in
  let info = Cmd.info "audit" ~doc in
  (Term.const Audit, info)

let hydrate_cmd _ =
  let all =
    let doc = "Backfill blobs reachable from all refs, not just HEAD" in
    Arg.(value & flag & info [ "all" ] ~doc)
  in
  let doc =
    "Fetch new upstream changes and, in a partial clone, backfill missing blobs"
  in
  let info = Cmd.info "hydrate" ~doc in
  ( (let+ all in
     Hydrate { all }),
    info )

let maintenance_cmd _ =
  let aggressive =
    let doc =
      "Expire all reflogs now, run gc --aggressive --prune=now and a full \
       fsck. Slow, and discards reflog history"
    in
    Arg.(value & flag & info [ "aggressive" ] ~doc)
  in
  let no_fetch =
    let doc = "Skip fetching from remotes" in
    Arg.(value & flag & info [ "no-fetch" ] ~doc)
  in
  let doc = "Run repository maintenance" in
  let info = Cmd.info "maintenance" ~doc in
  ( (let+ aggressive and+ no_fetch in
     Maintenance { aggressive; fetch = not no_fetch }),
    info )

let () =
  Dotfiles.Application.run "git-alias" ~doc:"Git aliases"
    ~cmd:(`SubCmds [ bare_clone_cmd; audit_cmd; hydrate_cmd; maintenance_cmd ])
    main

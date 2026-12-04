type git_alias = BareClone of { url : string } | Audit | Hydrate | Maintenance
[@@deriving show]

let rec task copts git_alias env =
  let process_mgr = Eio.Stdenv.process_mgr env in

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
      Dotfiles.Shell.run ~copts process_mgr
        [ "git"; "count-objects"; "--verbose"; "--human-readable" ]
  | Hydrate ->
      Dotfiles.Shell.run ~copts ~tty:true process_mgr
        [ "git"; "fetch"; "origin"; "--no-auto-gc"; "--prune"; "--refetch" ]
  | Maintenance ->
      task copts Hydrate env;
      Dotfiles.Shell.run ~copts process_mgr [ "git"; "worktree"; "prune" ];
      Dotfiles.Shell.run ~copts process_mgr
        [
          "git";
          "reflog";
          "expire";
          "--expire=now";
          "--expire-unreachable=now";
          "--all";
        ];
      Dotfiles.Shell.run ~copts process_mgr
        [ "git"; "gc"; "--prune=now"; "--aggressive" ];
      Dotfiles.Shell.run ~copts process_mgr [ "git"; "fsck" ]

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
  let doc = "Hydrate partial clone" in
  let info = Cmd.info "hydrate" ~doc in
  (Term.const Hydrate, info)

let maintenance_cmd _ =
  let doc = "Run repository maintenance" in
  let info = Cmd.info "maintenance" ~doc in
  (Term.const Maintenance, info)

let () =
  Dotfiles.Application.run "git-alias" ~doc:"Git aliases"
    ~cmd:(`SubCmds [ bare_clone_cmd; audit_cmd; hydrate_cmd; maintenance_cmd ])
    main

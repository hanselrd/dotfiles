let
  lib = import ../modules/lib/_nixpkgs-lib.nix;

  blue = lib.fileContents ./keys/blue.pub;
  yellow = lib.fileContents ./keys/yellow.pub;
  white = lib.fileContents ./keys/white.pub;

  secrets = {
    "bookmarks.html" = [ blue ];
    "claude-code-oauth-token" = [ blue ];
    "gh-token" = [ blue ];
    "smb-data-creds" = [ blue ];

    "cmd/rts/main.go" = [ yellow ];
    "go.mod" = [ yellow ];
    "go.sum" = [ yellow ];
    "internal/rts/build.go" = [ yellow ];
    "internal/rts/build_test.go" = [ yellow ];
    "internal/rts/debug.go" = [ yellow ];
    "internal/rts/debug_test.go" = [ yellow ];
    "internal/rts/links.go" = [ yellow ];
    "internal/rts/links_test.go" = [ yellow ];
    "internal/rts/packages.go" = [ yellow ];
    "internal/rts/packages_test.go" = [ yellow ];
    "internal/rts/reset.go" = [ yellow ];
    "internal/rts/reset_test.go" = [ yellow ];
    "internal/rts/rts.go" = [ yellow ];
    "internal/rts/rts_test.go" = [ yellow ];
    "modules/work.nix" = [ yellow ];
    "work-email" = [ yellow ];
    "work-glab-host" = [ yellow ];
    "work-glab-token" = [ yellow ];
  };
in
lib.mapAttrs' (
  name: publicKeys:
  lib.nameValuePair "${name}.age" {
    publicKeys = publicKeys ++ [ white ];
    armor = true;
  }
) secrets

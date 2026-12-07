let
  removeSuffix =
    suffix:
    let
      sufLen = builtins.stringLength suffix;
    in
    if builtins.isPath suffix then
      throw "removeSuffix: The first argument (${builtins.toString suffix}) is a path value, but only strings are supported."
    else
      str:
      let
        sLen = builtins.stringLength str;
      in
      if sufLen <= sLen && suffix == builtins.substring (sLen - sufLen) sufLen str then
        builtins.substring 0 (sLen - sufLen) str
      else
        str;

  fileContents =
    let
      removeNewlineSuffix = removeSuffix "\n";
    in
    file: removeNewlineSuffix (builtins.readFile file);

  blue = fileContents ./keys/blue.pub;
  yellow = fileContents ./keys/yellow.pub;
  white = fileContents ./keys/white.pub;

  secrets = {
    "bookmarks.html" = [ blue ];
    "claude-code-oauth-token" = [ blue ];
    "gh-token" = [ blue ];
    "smb-data-creds" = [ blue ];

    "modules/work/default.nix" = [ yellow ];
    "modules/work/init.sh" = [ yellow ];
    "modules/work/init2.sh" = [ yellow ];
    "src/bin/dune" = [ yellow ];
    "src/bin/rts.ml" = [ yellow ];
    "src/lib/dune" = [ yellow ];
    "src/lib/scripts.ml" = [ yellow ];
    "work-email" = [ yellow ];
    "work-glab-host" = [ yellow ];
    "work-glab-token" = [ yellow ];
  };
in
builtins.listToAttrs (
  builtins.map (name: {
    name = "${name}.age";
    value = {
      publicKeys = secrets.${name} ++ [ white ];
      armor = true;
    };
  }) (builtins.attrNames secrets)
)

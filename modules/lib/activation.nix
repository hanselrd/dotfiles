{ inputs, lib, ... }:
let
  inherit (inputs) home-manager;

  activationText =
    {
      pkgs,
      name,
      file,
      text,
      runAlways ? false,
      useSymlink ? true,
      ignoreError ? false,
    }:
    let
      script = pkgs.writeShellScript "${name}.sh" text;

      install =
        if useSymlink then
          ''
            ${lib.getExe' pkgs.coreutils "mkdir"} -p "$(${lib.getExe' pkgs.coreutils "dirname"} "$file")"
            ${lib.getExe' pkgs.coreutils "ln"} -sf "$new_file" "$file"
          ''
        else
          ''
            ${lib.getExe' pkgs.coreutils "install"} -DT -m 400 "$new_file" "$file"
          '';

      run = ''
        ${lib.getExe pkgs.dash} "$new_file" ${lib.optionalString ignoreError "|| ${lib.getExe' pkgs.coreutils "true"}"}
      '';

      ifChanged =
        body:
        if runAlways then
          body
        else
          ''
            if ! ${lib.getExe' pkgs.diffutils "cmp"} -s "$file" "$new_file"; then
            ${body}fi
          '';
    in
    ''
      file=${file}
      new_file=${script}
      ${ifChanged (install + run)}'';
in
{
  lib = {
    mkNixosActivationScript =
      name:
      args@{
        deps ? [ ],
        ...
      }:
      {
        text = activationText (
          lib.mergeAttrsList [
            (lib.removeAttrs args [ "deps" ])
            {
              inherit name;
              file = "/root/.cache/nix/activation/${name}";
            }
          ]
        );
        inherit deps;
      };

    mkHomeActivationScript =
      name:
      args@{
        config,
        deps ? [ ],
        ...
      }:
      home-manager.lib.hm.dag.entryAfter ([ "installPackages" ] ++ deps) (
        activationText (
          lib.mergeAttrsList [
            (lib.removeAttrs args [
              "config"
              "deps"
            ])
            {
              inherit name;
              file = "${config.xdg.cacheHome}/nix/activation/${name}";
            }
          ]
        )
      );
  };
}

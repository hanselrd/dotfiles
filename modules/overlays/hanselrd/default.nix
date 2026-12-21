{ self, lib, ... }:
let
  parts = [
    ./_text.nix
    ./_write-posix-shell-application.nix
  ];
in
{
  overlays.hanselrd = final: _prev: {
    hanselrd = lib.makeScope final.newScope (
      finalScope:
      parts |> lib.map (part: import part { inherit self lib; } final finalScope) |> lib.mergeAttrsList
    );
  };
}

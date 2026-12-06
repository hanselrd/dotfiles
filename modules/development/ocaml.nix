{
  modules.home.development-ocaml = { pkgs, ... }: {
    home.packages = with pkgs; [
      dune
      gcc
      ocaml
      ocamlPackages.cppo
      ocamlPackages.ocaml-lsp
      ocamlPackages.odoc
      ocamlPackages.utop
      ocamlformat
      opam
    ];
  };
}

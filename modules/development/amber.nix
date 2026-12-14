{
  modules.home.development-amber = { pkgs, ... }: {
    home.packages = with pkgs; [
      amber-lang
      amber-lsp
    ];
  };
}

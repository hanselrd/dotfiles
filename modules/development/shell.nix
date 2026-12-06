{
  modules.home.development-shell = { pkgs, ... }: {
    home.packages = with pkgs; [
      shellcheck
      shfmt
    ];
  };
}

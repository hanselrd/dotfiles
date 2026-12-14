{
  modules.home.development-shell = { pkgs, ... }: {
    home.packages = with pkgs; [
      bash-language-server
      shellcheck
      shfmt
    ];
  };
}

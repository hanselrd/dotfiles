{
  modules.home.development-gleam = { pkgs, ... }: {
    home.packages = with pkgs; [
      erlang
      gleam
      rebar3
    ];
  };
}

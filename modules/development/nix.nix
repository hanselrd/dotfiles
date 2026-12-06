{
  modules.home.development-nix = { pkgs, ... }: {
    home.packages = with pkgs; [
      alejandra
      nil
      nixfmt
      nixpkgs-fmt
    ];
  };
}

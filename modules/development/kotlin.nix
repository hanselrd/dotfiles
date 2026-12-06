{
  modules.home.development-kotlin = { pkgs, ... }: {
    home.packages = with pkgs; [
      gradle
      kotlin
      kotlin-language-server
    ];
  };
}

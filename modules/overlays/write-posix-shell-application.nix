{
  overlays.write-posix-shell-application = final: _prev: {
    writePosixShellApplication =
      args@{
        bashOptions ? [
          "errexit"
          "nounset"
        ],
        extraShellCheckFlags ? [ ],
        ...
      }:
      final.writeShellApplication (
        args
        // {
          inherit bashOptions;
          extraShellCheckFlags = [ "--shell=sh" ] ++ extraShellCheckFlags;
        }
      );
  };
}

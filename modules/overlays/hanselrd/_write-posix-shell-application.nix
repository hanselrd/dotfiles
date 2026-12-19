{ ... }: final: _finalScope: {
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
}

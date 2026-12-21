{ lib, ... }: final: _finalScope: {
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
      lib.mergeAttrsList [
        args
        {
          inherit bashOptions;
          extraShellCheckFlags = [ "--shell=sh" ] ++ extraShellCheckFlags;
        }
      ]
    );
}

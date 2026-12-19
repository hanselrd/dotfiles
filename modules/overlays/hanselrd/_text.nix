{ lib, ... }: final: finalScope: {
  readCommand =
    name: buildEnv: buildCommand:
    lib.fileContents (final.runCommand name buildEnv buildCommand);

  bannerText =
    {
      font ? "standard",
      width ? 80,
      justify ? "left",
    }:
    text:
    finalScope.readCommand "banner-text" { }
      "${lib.getExe final.figlet} \"${text}\" -f ${font} -w ${lib.toString width} ${
        if justify == "left" then
          "-l"
        else if justify == "center" then
          "-c"
        else if justify == "right" then
          "-r"
        else
          "-x"
      } > $out";

  rainbowText =
    text:
    finalScope.readCommand "rainbow-text" { }
      "${lib.getExe final.lolcat} -f ${final.writeText "rainbow-text-file" text} > $out";

  pastelText =
    {
      fgColor ? "default",
      bgColor ? null,
      bold ? false,
      italic ? false,
      underline ? false,
      noNewline ? true,
      escapeStyle ? null,
    }:
    text:
    finalScope.readCommand "pastel-text" { }
      "${lib.getExe' final.coreutils "cat"} ${final.writeText "pastel-text-file" text} | ${lib.getExe final.pastel} -f paint ${
        if noNewline then "-n" else ""
      } \"${fgColor}\" ${
        if bgColor != null then "--on \"${bgColor}\"" else ""
      } ${if bold then "--bold" else ""} ${if italic then "--italic" else ""} ${
        if underline then "--underline" else ""
      } | ${lib.getExe final.gnused} 's/\\x1b/${
        if escapeStyle == "bash" then
          "\\\\e"
        else if escapeStyle == "octal" then
          "\\\\033"
        else if escapeStyle == "hex" then
          "\\\\x1b"
        else if escapeStyle == "unicode" then
          "\\\\u001b"
        else if escapeStyle == "unicode-rust" then
          "\\\\u{1b}"
        else
          "\\x1b"
      }/g' > $out";

  ansiText =
    {
      style ? "clear",
      escapeStyle ? "direct",
    }:
    text:
    let
      ansiStyle =
        finalScope.readCommand "ansi-text-style" { }
          "${lib.getExe final.ansi} ${style} --escape-style=${escapeStyle} > $out";
      ansiReset =
        finalScope.readCommand "ansi-text-reset" { }
          "${lib.getExe final.ansi} reset --escape-style=${escapeStyle} > $out";
    in
    lib.concatMapStringsSep "\n" (x: ansiStyle + x + ansiReset) (lib.splitString "\n" text);

  currentTimeUtcPretty = finalScope.readCommand "current-time-utc-pretty" {
    currentTime = builtins.currentTime;
  } "${lib.getExe' final.coreutils "date"} --utc +\"%a %Y-%m-%dT%H:%M:%SZ\" > $out";

  currentTimePretty =
    tz:
    finalScope.readCommand "current-time-pretty" {
      buildInputs = [ final.tzdata ];
      currentTime = builtins.currentTime;
    } "TZ=${tz} ${lib.getExe' final.coreutils "date"} +\"%a %Y-%m-%dT%H:%M:%S%z %Z\" > $out";
}

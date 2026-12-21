{ self, lib, ... }: {
  lib.packageSets = {
    base =
      pkgs: with pkgs; [
        age
        agenix
        coreutils
        cpio
        curl
        diffutils
        dmidecode
        file
        findutils
        gawk
        glow
        gnugrep
        gnumake
        gnupatch
        gnused
        gnutar
        gzip
        hexxy
        jq
        killall
        less
        lm_sensors
        lsb-release
        man-db
        ncdu
        nix
        nix-diff
        objconv
        pfetch
        pkg-config
        procps
        putter
        rsync
        ssh-to-age
        strace
        sysstat
        tree
        tzdata
        universal-ctags
        unzip
        wget
        which
        xxd
        xz
        zlib
        zstd
      ];

    standard =
      pkgs:
      self.lib.packageSets.base pkgs
      ++ (with pkgs; [
        # ventoy
        (lib.hiPrio stress)
        android-tools
        ansible
        atool
        cowsay
        fd
        ffmpeg
        figlet
        flock
        fortune
        graphviz
        httpie
        hyperfine
        imagemagick
        lolcat
        nmap
        restic
        speedtest-cli
        sshfs
        stow
        tlp
        tokei
        tshark
        udisks
        wireguard-tools
        yt-dlp
      ]);

    all =
      pkgs:
      self.lib.packageSets.standard pkgs
      ++ (with pkgs; [
        arandr
        bottles
        brave
        dbeaver-bin
        heroic
        libreoffice-fresh
        lutris
        mesa
        mesa-demos
        protonup-qt
        renderdoc
        vulkan-tools
        wineWow64Packages.stableFull
        winetricks
        zoom-us
      ]);
  };
}

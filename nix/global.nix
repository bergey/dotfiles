{pkgs, system}:
let
    bootstrap = import ./bootstrap.nix {inherit pkgs;};
    # minimal derivation, ensures that we depend on specific bootstrap envs
    bootstrap-prebuild = with pkgs; (derivation {
      name = "bootstrap-envs";
      builder = "${bash}/bin/bash";
      args = [ "-c" "$coreutils/bin/mkdir $out; echo foo > $out/bootstrap-envs" ];
      inherit coreutils system;
      inherit (bootstrap) javascript python;
    });

    pinned = let pin = import ./pinned.nix;
             in args: pin (args // {inherit system;});

    in {
      global = (with pkgs; [
        atool
        bash-completion
        brotli
        dtach
        git
        gnumake
        htop
        jq yq
        just
        lftp
        lrzip
        nmap
        rclone
        rsync
        shellcheck
        watch
        wget
        xz
        zstd

        # rust posix replacements / enhancements
        bat
        choose
        dust # https://github.com/bootandy/dust
        fd
        hexyl
        hyperfine
        procs
        sd
        tokei
      ]);

      linux = with pkgs; [
        # (agda.withPackages (a: [ a.standard-library ]))
        acpi
        borgbackup
        clickhouse
        curl
        docker
        file
        gcc
        inotify-tools
        lsof
        psmisc # pstree &c
        bpftrace
        sysstat
        perf-tools
      ];

      darwin = with pkgs; [
        bashInteractive
        nix
      ];
      # programs I install outside Nix:
      # 1Password amphetamine daisydisk karabiner magnet slack spotify xquartz zotero

      workstation = with pkgs; [
        aspell
        aspellDicts.en
        bootstrap-prebuild
        direnv
        (pinned { # 2026-12-25 tests fail, hold back
          package = p: p.fastmod;
          sha256 = "sha256-NxW4dvb9hbBje56jymYsBWiG0ychvcbDJknuLDnO7zE=";
          rev = "23bf3288d87fd6d46b0f2ef6e7050b770839f5d6";
        })
        gnupg
        graphviz
        jujutsu
        kondo
        mise
        mr
        mold
        mu
        nix-prefetch-git
        nix-tree
        oranda
        ripgrep
        sqlite
        stow
        textql
        (pinned {
          package = p: p.typescript-language-server;
          sha256 = "sha256-XK4KceonkwD8LuMAt/vNrz982mXJM5jeHAxMwsUXXAQ=";
          rev = "6510408d147d8c5e6d76043e899e9251756f6a75";
        })
        typos
        watchexec
        xlsfonts
        yaml2json
        python3.pkgs.yamllint
      ];

      rust = with pkgs; [
        cargo-deny
        cargo-dist
        cargo-edit
        cargo-geiger
        cargo-nextest
        rustup
        sqlx-cli
        wasm-pack
      ];

      linux-workstation = with pkgs; [
        alacritty
        cook-cli
        crawl
        firefox
        gphoto2
        id3v2
        imagemagick
        isync
        maim # screenshots
        inkscape # broken M1 2022-06-16
        pavucontrol
        perlPackages.ImageExifTool
        transmission_4
        xev
        zathura
        # zotero broken https://github.com/NixOS/nixpkgs/issues/568692
        # zotero # broken M1 2022-05-03
        (pinned {
          package = p: p.zotero;
          sha256 = "sha256-xJ+X4hBtOcAFGBOe5nAMyMUeF9foJBmIOu3NjBqBycU=";
          rev = "4975466d324710c576dc11ad614684e6bd8cad8e";
        })
      ];

      # some things don't work on ubuntu?
      nixos = with pkgs; [
        calibre
        # dropbox-cli # unfree
      ];

      server = [];
    }

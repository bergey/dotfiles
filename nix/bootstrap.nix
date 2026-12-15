{pkgs ? import ./nixpkgs.nix {} }:

let
  mkBootstrap = env:
    if pkgs.lib.inNixShell
    then pkgs.mkShell (env // {
      buildInputs = env.paths;
      name = "bootstrap-" + env.name;
    })
    else pkgs.buildEnv {inherit (env) name paths;};

  haskellEnv = ghc: with pkgs;
    (if stdenv.isDarwin then [] else [ cabal2nix ]) ++
    [
      cabal-install
      haskellPackages.alex
      haskellPackages.happy
      (haskell.lib.dontCheck haskellPackages.hasktags)
      haskellPackages.hlint
      haskellPackages.hpack
      stack
      zlib
      ghc
    ];

in with pkgs; {

  # I think I don't use these, or should only install for specific projects
  # 2026-07-30 keep them here a few months to see
  old = mkBootstrap {
    name = "old";
    paths = [
      capnproto
      capnproto-rust
      editorconfig-core-c
      gh
      git-lfs
      ledger
      tmux
      zed-editor

      arduino
      feh
      kdePackages.filelight
      yarn
    ];
  };

  alloy = mkBootstrap {
    name = "alloy";
    paths = [
      alloy6
      minisat
      cryptominisat
    ];
  };

  ansible = mkBootstrap {
    name = "ansible";
    paths = [
      ansible
      (python3.withPackages (pyp: with pyp; [
        requests
        pyvmomi
      ]))
    ];
  };

  binary = mkBootstrap {
    name = "binary";
    paths = [
      bind
      binutils
    ] ++ (if stdenv.isDarwin then [
    ] else [
      intel-gpu-tools
      glxinfo
      opencl-info
      smem
      pciutils
    ]);
  };

  c = mkBootstrap {
    name = "c";
    paths = [
      gcc
      libtirpc
    ];
  };

  clojure = mkBootstrap {
    name = "clojure";
    paths = [
      clojure
      leiningen
    ];
  };

  draft = mkBootstrap {
    name = "draft";
    paths = [
      wasm-pack
      yarn
      clang
    ];
    LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
  };

  erlang = mkBootstrap {
    name = "erlang";
    paths = [
      erlang
      elixir
      rebar
    ];
  };

  gcp = mkBootstrap {
    name = "gcp";
    paths = [
      google-cloud-sdk
      kubectl
    ];
  };

  haskell = mkBootstrap {
    name = "haskell";
    paths = haskellEnv (haskellPackages.ghcWithPackages
      (ps: with ps; [ containers vector bytestring text hashable deepseq unordered-containers shake ]));
  };

  "haskell-810" = mkBootstrap {
    name = "haskell-810";
    paths = haskellEnv haskell.compiler.ghc8107;
  };

  "haskell-head" = mkBootstrap {
    name = "haskell-head";
    paths = haskellEnv haskell.compiler.ghcHEAD;
  };

  # haskell-prof = mkBootstrap {
  #   name = "haskell-prof";
  #   paths = haskellEnv
  #     ((haskell.compiler.ghc884.override { ghcFlavour = "prof"; })
  #       .overrideAttrs (oldAttrs: rec {
  #         patches = [ ./0001-DYNAMIC_GHC_PROGRAMS-for-prof-build.patch ];
  #         # pass RTS options to ghc on every call
  #         # RTS opts in stack --ghc-options doesn't reach the build invocation, only configure
  #         postInstall = oldAttrs.postInstall + ''
  #           sed -i -e 's/exec "$executablename"/exec "$executablename" +RTS -p -t -s -RTS/' "$out/bin/ghc"
  #           '';
  #       }));
  #     ++ (stack.overrideAttrs (oldAttrs: {
  #       patches = [ ./0001-hack-always-accept-system-ghc.patch ];
  #     }))
  # };

  idris = mkBootstrap {
    name = "idris";
    paths = [
      idris
    ];
  };

  java = mkBootstrap {
    name = "java";
    paths = with pkgs; [
      jdk
      scala
    ];
  };

  javascript = mkBootstrap {
    name = "javascript";
    paths = with pkgs; [
      nodejs
      python3.pkgs.jsmin
      pnpm
    ];
  };

  julia = mkBootstrap {
    name = "julia";
    paths = [
      (pkgs.julia-bin.withPackages [
        "Distributions"
        "Gadfly"
        "RDatasets"
        "Revise"
        "StatsBase"
      ])
    ];
  };

  network = mkBootstrap {
    name = "network";
    paths = [
      mkcert
      wireshark
      wrk
    ];
  };

  pandoc = mkBootstrap {
    name = "pandoc";
    paths = [
      pkgs.pandoc
    ];
  };

  psql = mkBootstrap {
    name = "psql";
    paths = [
      postgresql
    ];
  };

  python = mkBootstrap {
    name = "python";
    paths = with python3.pkgs; [
      flake8
      ipython
      python
      uv
    ];
  };

  R = mkBootstrap {
    name = "R";
    paths = [
      (rWrapper.override{ packages = with rPackages; [ tidyverse promr ]; })
    ];
  };

  racket = mkBootstrap {
    name = "racket";
    paths = [
      (if stdenv.isDarwin then racket-minimal else racket)
    ];
  };

  ruby = mkBootstrap {
    name = "ruby";
    paths = with rubyPackages; [
      ruby
      solargraph
      rubocop
    ];
  };

  rust = mkBootstrap { # rustup simpler
    name = "rust";
    paths = [
      cargo
      rustc
      libiconv
    ];
  };

  scala = mkBootstrap {
    name = "scala";
    paths = with pkgs; [
      sbt
      scala
    ];
  };

  packer = mkBootstrap {
    name = "packer";
    paths = [
      packer
      r10k
      vagrant
    ];
  };

  latex = mkBootstrap {
    name = "latex";
    paths = [
      (texlive.combine { inherit (texlive) scheme-small tex-gyre; })
    ];
    FONTCONFIG_FILE = makeFontsConf { fontDirectories = texlive.tex-gyre.pkgs; };
  };

  unison = mkBootstrap {
    name = "unison";
    paths = [
      unison-ucm
    ];
  };

  vcs = mkBootstrap {
    name = "vcs";
    paths = [
      cvs
      mercurial
      sapling
      subversion
    ];
  };

  wasm = mkBootstrap {
    name = "wasm";
    paths = [
      binaryen
      wabt
    ];
  };

} // (if stdenv.isDarwin then {} else {

    rocq = mkBootstrap {
      name = "rocq";
      paths = [
        # coq_8_20
        (rocq-core.withPackages (ps: with ps; [
          stdlib
        ]))
        #    coqPackages_8_6.dpdgraph
        #    coqPackages_8_6.coq-ext-lib
      ];
    };

  souffle = mkBootstrap { # broken MacOS 2022-04-03
      name = "souffle";
      paths = [
      souffle
      ];
  };

})

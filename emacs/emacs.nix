{pkgs}:
(pkgs.emacsPackagesFor pkgs.emacs).emacsWithPackages (epkgs: (with epkgs; [

    # unison-ts-mode
  (melpaBuild {
      pname = "unison-ts-mode";
      version = "20261112"; # date of commit
      src = pkgs.fetchFromGitHub {
        owner = "fmguerreiro";
        repo = "unison-ts-mode";
        rev = "08b47a04cee62b440a680e614febf1e1d1576e06";
        hash = "sha256-Q8+h851VOIFiVpa9jo+mNa2VQ+qmwbsRM8r2u6YyOhs=";
      };
      # elisp dependencies
      packageRequires = [
      ];
    })

  (melpaBuild {
    pname = "cook-mode";
    version = "20261112"; # date of commit
    src = pkgs.fetchFromGitHub {
      owner = "cooklang";
      repo = "cook-mode";
      rev = "249d195a5da5864ed6923fa34e89c2cc6f754740";
      hash = "sha256-ULLc0auJ/Gr4sbL/I6iQxlHOs6spBxafjYQqRhZA3Bk=";
    };
    # elisp dependencies
    packageRequires = [
    ];
  })

    # agda2-mode # broken on M1? 2022-05-07
    # pkgs.emacsPackages.proofgeneral_HEAD
    add-node-modules-path
    auto-compile
    buffer-move
    capnp-mode
    clojure-mode
    coffee-mode
    color-identifiers-mode
    company
    company-c-headers
    coterm
    counsel
    counsel-dash
    csv-mode
    dash # list library
    dash-docs
    default-text-scale
    diminish
    direnv
    dockerfile-mode
    dumb-jump
    eat
    emmet-mode
    emms
    ess
    evil
    evil-collection
    exec-path-from-shell
    f
    feature-mode
    fic-mode
    flymake-clippy
    fsharp-mode
    git-link
    go-mode
    groovy-mode
    haskell-mode
    helpful
    highlight-escape-sequences
    highlight-indent-guides
    highlight-quoted
    hydra
    idris-mode
    inf-ruby
    ivy
    json5-ts-mode
    julia-ts-mode
    julia-repl
    just-mode
    kotlin-mode
    magit
    markdown-mode
    merlin
    mu4e
    native-complete
    nginx-mode
    nix-mode
    nodejs-repl
    org
    org-cliplink
    orgit
    outline-indent
    ox-gfm
    ox-jira
    ox-reveal
    pandoc-mode
    persp-projectile
    perspective
    pest-mode
    poly-markdown
    polymode
    pov-mode
    powershell
    prettier
    projectile
    protobuf-mode
    purescript-mode
    python
    py-isort
    pyvenv
    racket-mode
    rainbow-delimiters
    rainbow-mode
    rbs-mode
    real-auto-save
    rg
    rspec-mode
    rubocop
    ruby-test-mode
    rust-mode
    s
    sed-mode
    smartparens
    swift-mode
    systemd
    telephone-line
    terraform-mode
    toml-mode
    treesit-grammars.with-all-grammars
    tuareg
    typescript-mode
    undo-fu
    unfill
    vc-jj
    w3m
    web-mode
    window-number
    yaml-mode
  ]
  ))

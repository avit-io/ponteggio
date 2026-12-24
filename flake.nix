{
  description = "Ponteggio: agents and terminals in buffers of Emacs, and a line that says which one waits for you";

  # Sinopia is the library this is written on, and the check of the subset it is written in
  # (tools/good-parts.el). Its nixpkgs is ours: one Emacs for both.
  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Mestiere: what stands between an agent and Ponteggio, the events, the readers of ACP and of the
  # hooks, and the harness of a model.  Its Sinopia, its Ocra, its Taccuino and its Capitolato are
  # ours.
  inputs.mestiere = {
    url = "github:avit-io/mestiere";
    inputs.nixpkgs.follows = "sinopia/nixpkgs";
    inputs.sinopia.follows = "sinopia";
    inputs.ocra.follows = "ocra";
    inputs.taccuino.follows = "taccuino";
    inputs.capitolato.follows = "capitolato";
  };
  # Spolvero: the pages are written on it.  Its Sinopia, its Ocra and its Taccuino are ours.
  inputs.spolvero = {
    url = "github:avit-io/spolvero";
    inputs.sinopia.follows = "sinopia";
    inputs.ocra.follows = "ocra";
    inputs.taccuino.follows = "taccuino";
  };
  # Ocra, the visual language of avit-io, which writes the site. As source, without evaluating
  # its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";
  # Capitolato: it writes the laws that are claims in the design as tests, and its skill says how
  # claims are proposed and code is written against them.
  # Its nixpkgs, its Sinopia and its Ocra are ours.
  inputs.capitolato = {
    url = "github:avit-io/capitolato";
    inputs.nixpkgs.follows = "sinopia/nixpkgs";
    inputs.sinopia.follows = "sinopia";
    inputs.ocra.follows = "ocra";
  };

  outputs = { self, nixpkgs, sinopia, mestiere, spolvero, ocra, taccuino, capitolato }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
      # The Emacs of the checks and of the shell: with what Ponteggio needs that is not Sinopia.
      emacs = pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.acp epkgs.mcp-server-lib epkgs.eat ]);

      # The site: the guide (guida/), a page a chapter, as Ocra writes a folder of Org. Nothing is
      # evaluated: the answers are in the files.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "ponteggio"; src = ./guida; };

      # The skills for who works here: ours are in .agents/skills, these are of others.
      # nix run .#skills writes them there.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = {
          inherit (sinopia.lib.skills) good-parts law-first refactoring;
          inherit (capitolato.lib.skills) capitolato;
          inherit (mestiere.lib.skills) mestiere;
        };
      };
    in
    {
      # For those who want Ponteggio in their own Emacs: it joins the packages of every Emacs,
      # with Sinopia, Mestiere and Spolvero, so `emacs.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])`
      # has the four.  The overlays of Mestiere and of Spolvero have that of Sinopia in them.
      overlays.default = nixpkgs.lib.composeManyExtensions [
        mestiere.overlays.default
        spolvero.overlays.default
        (final: prev: {
          emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
            ponteggio = efinal.trivialBuild {
              pname = "ponteggio";
              version = "0.1.0";
              src = ./lisp;
              # acp: the Agent Client Protocol, in which a session speaks to its agent; mcp-server-lib:
              # the tools it is given, over MCP.
              packageRequires = [ efinal.sinopia efinal.mestiere efinal.spolvero efinal.acp efinal.mcp-server-lib ];
            };
          });
        })
      ];

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.ponteggio;
        # nix build .#site → the guide as a site (https://avit-io.github.io/ponteggio/)
        inherit site;
        # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
        skills = skills.program;
      };

      checks.${system} = {
        inherit site;
        # The skills in the repository are those of flake.lock, and ours are well made.
        skills = skills.check;

        # No warning is let through, and the laws as tests: the ones of the effect too, on the
        # frame of the batch.
        lisp = pkgs.runCommand "ponteggio-test-lisp"
          {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              # docs: a test holds the design and the laws together.
              fileset = pkgs.lib.fileset.unions [ ./lisp ./test ./docs ];
            };
            # ripgrep: the tools of the reader search with it.  git: the worktrees are its.
            nativeBuildInputs = [ emacs pkgs.ripgrep pkgs.gitMinimal ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          emacs --batch -Q -L lisp -L ${sinopia}/lisp -L ${mestiere}/lisp -L ${spolvero}/lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -L ${sinopia}/lisp -L ${mestiere}/lisp -L ${spolvero}/lisp -l ${sinopia}/tools/good-parts.el \
            $(for test in test/*-test.el; do echo "-l $test"; done) -f ert-run-tests-batch-and-exit
          touch $out
        '';

        # The laws that are claims in the design are the tests there are: who changes one side only
        # is told.  To write them again: make laws.
        laws = pkgs.runCommand "ponteggio-test-laws"
          { nativeBuildInputs = [ capitolato.packages.${system}.elisp ]; } ''
          export HOME=$TMPDIR
          cp ${./docs/design.org} design.org
          capitolato-elisp design.org ponteggio-laws yard | diff -u ${./test/ponteggio-laws.el} -
          touch $out
        '';

        # The package, as another flake would take it: an Emacs that has it finds it, and
        # Sinopia with it.
        package = pkgs.runCommand "ponteggio-test-package"
          { nativeBuildInputs = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])) ]; } ''
          export HOME=$TMPDIR
          emacs --batch --eval "(progn (require 'ponteggio) (princ (ponteggio-state-mark (ponteggio-state-working))))"
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ emacs pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}

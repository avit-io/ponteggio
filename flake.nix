{
  description = "Ponteggio: agents and terminals in buffers of Emacs, and a line that says which one waits for you";

  # Sinopia is the library this is written on, and the check of the subset it is written in
  # (tools/good-parts.el). Its nixpkgs is ours: one Emacs for both.
  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, the visual language of avit-io, for the colours of the site. As source, without
  # evaluating its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";

  outputs = { self, nixpkgs, sinopia, ocra, taccuino }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
      # The Emacs of the checks and of the shell: with what Ponteggio needs that is not Sinopia.
      emacs = pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.acp epkgs.mcp-server-lib epkgs.eat ]);

      # The site: the guide (guida/), a page a chapter, with Org's own HTML export, in the colours
      # of Ocra (make site). It needs only Emacs.
      site = pkgs.runCommand "ponteggio-site"
        {
          nativeBuildInputs = [ pkgs.emacs-nox pkgs.gnumake ];
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./guida ./site ./tools/sito.el ./Makefile ];
          };
        } ''
        export HOME=$TMPDIR
        cp -r $src src && chmod -R u+w src && cd src
        make site OCRA=${ocra}/lisp
        cp -r _build/ponteggio $out
      '';

      # The skills for who works here: ours are in .agents/skills, these are of others.
      # nix run .#skills writes them there.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from.law-first = sinopia.lib.skills.law-first;
      };
    in
    {
      # For those who want Ponteggio in their own Emacs: it joins the packages of every Emacs,
      # with Sinopia, so `emacs.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])` has both.
      overlays.default = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          ponteggio = efinal.trivialBuild {
            pname = "ponteggio";
            version = "0.1.0";
            src = ./lisp;
            # acp: the Agent Client Protocol, in which a session speaks to its agent; mcp-server-lib:
            # the tools it is given, over MCP.
            packageRequires = [ efinal.sinopia efinal.acp efinal.mcp-server-lib ];
          };
        });
      });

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
            # ripgrep: the tools of the reader search with it.
            nativeBuildInputs = [ emacs pkgs.ripgrep ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          emacs --batch -Q -L lisp -L ${sinopia}/lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -L ${sinopia}/lisp -l ${sinopia}/tools/good-parts.el \
            $(for test in test/*-test.el; do echo "-l $test"; done) -f ert-run-tests-batch-and-exit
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

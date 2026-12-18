{
  description = "Ponteggio: tiles on a frame of Emacs, read, arranged and applied, with laws as tests";

  # Sinopia is the library this is written on, and the check of the subset it is written in
  # (tools/good-parts.el). Its nixpkgs is ours: one Emacs for both.
  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";

  outputs = { self, nixpkgs, sinopia }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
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
            packageRequires = [ efinal.sinopia ];
          };
        });
      });

      packages.${system}.default = pkgs.emacs-nox.pkgs.ponteggio;

      checks.${system} = {
        # No warning is let through, and the laws as tests: the ones of the effect too, on the
        # frame of the batch.
        lisp = pkgs.runCommand "ponteggio-test-lisp"
          {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              fileset = pkgs.lib.fileset.unions [ ./lisp ./test ];
            };
            nativeBuildInputs = [ pkgs.emacs-nox ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          emacs --batch -Q -L lisp -L ${sinopia}/lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -L ${sinopia}/lisp -l ${sinopia}/tools/good-parts.el \
            -l test/ponteggio-test.el -f ert-run-tests-batch-and-exit
          touch $out
        '';

        # The package, as another flake would take it: an Emacs that has it finds it, and
        # Sinopia with it.
        package = pkgs.runCommand "ponteggio-test-package"
          { nativeBuildInputs = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])) ]; } ''
          export HOME=$TMPDIR
          emacs --batch --eval "(progn (require 'ponteggio) (princ (ponteggio-pontata-arrange '(200 50) (list (ponteggio-tile \"a\" 80)))))"
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ pkgs.emacs-nox pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}

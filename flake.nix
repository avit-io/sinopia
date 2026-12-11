{
  description = "Sinopia: Emacs Lisp read by its introducers and eliminators, with laws as tests";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      # ponytail: x86_64-linux only, like bottega and Intonaco; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };
    in
    {
      # For those who want Sinopia in their own Emacs: it joins the packages of every Emacs, so
      # `emacs.pkgs.withPackages (epkgs: [ epkgs.sinopia ])` has it, and (require 'sinopia) works.
      overlays.default = final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          sinopia = efinal.trivialBuild {
            pname = "sinopia";
            version = "0.1.0";
            src = ./lisp;
          };
        });
      };

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.sinopia;

        # What `#!/usr/bin/env giornata` finds: an Emacs that has Sinopia, running the script
        # that follows. bin/giornata does the same with the Sinopia of a checkout.
        giornata = pkgs.writeShellScriptBin "giornata" ''
          exec ${pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.sinopia ])}/bin/emacs \
            -Q --batch -l sinopia-effect -f sinopia-script-run -- "$@"
        '';
      };

      checks.${system} = {
        # No warning is let through, the laws as tests, and the book's examples evaluated again.
        lisp = pkgs.runCommand "sinopia-test-lisp"
          {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              fileset = pkgs.lib.fileset.unions [ ./bin ./lisp ./test ./libro ./tools ];
            };
            nativeBuildInputs = [ pkgs.emacs-nox ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          emacs --batch -Q -L lisp --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el
          rm -f lisp/*.elc
          emacs --batch -Q -L lisp -l test/sinopia-test.el -f ert-run-tests-batch-and-exit
          touch $out
        '';

        # The package, as another flake would take it: an Emacs that has it finds it.
        package = pkgs.runCommand "sinopia-test-package"
          { nativeBuildInputs = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.sinopia ])) ]; } ''
          export HOME=$TMPDIR
          emacs --batch --eval "(progn (require 'sinopia) (princ (sinopia-codec-read sinopia-key \"C-x C-f\")))"
          touch $out
        '';

        # The launcher, as a script finds it: the arguments are the script's, not Emacs's.
        giornata = pkgs.runCommand "sinopia-test-giornata"
          { nativeBuildInputs = [ self.packages.${system}.giornata ]; } ''
          export HOME=$TMPDIR
          test "$(giornata ${./test/giornata/conta.el} --version 2>&1 || true)" = "--version: cannot be read"
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ pkgs.emacs-nox pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}

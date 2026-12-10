{
  description = "Sinopia: Emacs Lisp read by its introducers and eliminators, with laws as tests";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";

  outputs = { self, nixpkgs }:
    let
      # ponytail: x86_64-linux only, like bottega and Intonaco; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
    in
    {
      checks.${system}.lisp = pkgs.runCommand "sinopia-test-lisp"
        {
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./lisp ./test ./libro ./tools ];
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

      devShells.${system}.default = pkgs.mkShell {
        packages = [ pkgs.emacs-nox pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}

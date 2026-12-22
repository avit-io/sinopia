{
  description = "Sinopia: Emacs Lisp read by its introducers and eliminators, with laws as tests";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
  # Ocra, the visual language of avit-io, for the colours of the site. As source, without
  # evaluating its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };

  outputs = { self, nixpkgs, ocra }:
    let
      # ponytail: x86_64-linux only, like Intonaco; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: the book (libro/), a page a chapter, with Org's own HTML export, in the colours
      # of Ocra (make site). It needs only Emacs: nothing is evaluated, the answers are in the files.
      site = pkgs.runCommand "sinopia-site"
        {
          nativeBuildInputs = [ pkgs.emacs-nox pkgs.gnumake ];
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [ ./libro ./site ./tools/sito.el ./Makefile ];
          };
        } ''
        export HOME=$TMPDIR
        cp -r $src src && chmod -R u+w src && cd src
        make site OCRA=${ocra}/lisp
        cp -r _build/sinopia $out
      '';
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

      # The Emacs that has Sinopia, for the pkgs of the caller: what runs a script, and what
      # runs its tests (`emacs -Q --batch -l tests.el -f ert-run-tests-batch-and-exit`).
      lib.emacs = pkgs:
        (pkgs.extend self.overlays.default).emacs-nox.pkgs.withPackages (epkgs: [ epkgs.sinopia ]);

      # For those who offer a script as a program: `lib.giornata pkgs { name; script; }` is a
      # package whose bin/NAME runs SCRIPT, with the programs of runtimeInputs before the PATH it
      # finds, the variables of runtimeEnv in its environment, and the directories of loadPath
      # where `require' looks. It takes the pkgs of the
      # caller, so it is of whatever system they are.
      lib.giornata = pkgs: { name, script, runtimeInputs ? [ ], runtimeEnv ? { }, loadPath ? [ ] }:
        pkgs.writeShellApplication {
          inherit name runtimeInputs runtimeEnv;
          # A value of runtimeEnv may hold quotes, as JSON does: it is exported, never expanded.
          excludeShellChecks = [ "SC2089" "SC2090" ];
          text = ''
            exec ${self.lib.emacs pkgs}/bin/emacs -Q --batch ${pkgs.lib.concatMapStringsSep " " (dir: "-L ${dir}") loadPath} \
              -l sinopia-effect -f sinopia-script-run -- ${script} "$@"
          '';
        };

      # The skills for who writes code with Sinopia, by name: each the folder of a SKILL.md. Another
      # repository takes them with github:avit-io/taccuino.
      lib.skills = {
        law-first = ./.agents/skills/law-first;
        refactoring = ./.agents/skills/refactoring;
      };

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.sinopia;

        # nix build .#site → the book as a site (https://avit-io.github.io/sinopia/)
        inherit site;

        # What `#!/usr/bin/env giornata` finds: an Emacs that has Sinopia, running the script
        # that follows. bin/giornata does the same with the Sinopia of a checkout.
        giornata = pkgs.writeShellScriptBin "giornata" ''
          exec ${self.lib.emacs pkgs}/bin/emacs \
            -Q --batch -l sinopia-effect -f sinopia-script-run -- "$@"
        '';
      };

      checks.${system} = {
        inherit site;

        # A value of runtimeEnv reaches the script as it is, quotes too.
        giornata-env =
          let
            said = ''{"a": "b c", "d": "it's"}'';
            script = self.lib.giornata pkgs {
              name = "said";
              runtimeEnv.SAID = said;
              script = pkgs.writeText "said.el" ''
                ;;; -*- lexical-binding: t -*-
                (sinopia-script-main
                 (lambda (input) (list (sinopia-effect-out (cdr (assoc "SAID" (sinopia-script-input-env input)))))))
              '';
            };
          in
          pkgs.runCommand "sinopia-test-giornata-env" { inherit said; } ''
            export HOME=$TMPDIR
            test "$(${script}/bin/said)" = "$said"
            touch $out
          '';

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
          { nativeBuildInputs = [ (self.lib.emacs pkgs) ]; } ''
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

        # A person answers at the terminal, while the standard input is of the script; where
        # there is no terminal, no one is there.
        person = pkgs.runCommand "sinopia-test-person"
          { nativeBuildInputs = [ self.packages.${system}.giornata pkgs.util-linux ]; } ''
          export HOME=$TMPDIR
          cat > ask.el <<'EOF'
          ;;; -*- lexical-binding: t -*-
          (sinopia-script-main
           (lambda (_)
             (list (sinopia-effect-prompt "go? " (lambda (answer) (list (sinopia-effect-out (format "%S" answer))))))))
          EOF
          echo sì | script -qec "echo data | giornata ask.el" /dev/null | grep -F '(ok "sì")'
          setsid giornata ask.el < /dev/null | grep -F '(err no-person)'
          touch $out
        '';

        # A script as a program: it finds the programs it was given, and the library beside it.
        app = pkgs.runCommand "sinopia-test-app"
          {
            nativeBuildInputs = [
              (self.lib.giornata pkgs {
                name = "saluta";
                runtimeInputs = [ pkgs.hello ];
                runtimeEnv.SALUTO = "a b";
                loadPath = [
                  (pkgs.writeTextDir "casa.el" ''
                    ;;; -*- lexical-binding: t -*-
                    (defun casa-forte (text) (upcase text))
                    (provide 'casa)
                  '')
                ];
                script = pkgs.writeText "saluta.el" ''
                  ;;; -*- lexical-binding: t -*-
                  (require 'casa)
                  (sinopia-script-main
                   (lambda (input)
                     (list (sinopia-effect-ask
                            (list "hello" "--greeting"
                                  (alist-get "SALUTO" (sinopia-script-input-env input) nil nil (function equal)))
                            (pcase-lambda (`(ok ,text)) (list (sinopia-effect-out (casa-forte text))))))))
                '';
              })
            ];
          } ''
          export HOME=$TMPDIR
          test "$(saluta)" = "A B"
          touch $out
        '';

        # The tests of a script, as another flake would run them: the script is loaded and not
        # run, and its plan is taken without a world.
        script-test = pkgs.runCommand "sinopia-test-script-test"
          { nativeBuildInputs = [ (self.lib.emacs pkgs) ]; } ''
          export HOME=$TMPDIR
          emacs -Q --batch -l sinopia-effect --eval '(progn
            (sinopia-script-load "${./test/giornata/conta.el}")
            (unless (equal (sinopia-effect-denote (conta-plan (sinopia-script-input :argv (list "a")))
                                                  (list :files (list (cons "a" "TODO\n"))))
                           (list "1 a\n" "" 0 (list (cons "a" "TODO\n"))))
              (kill-emacs 1)))'
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [ pkgs.emacs-nox pkgs.gnumake ];
      };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}

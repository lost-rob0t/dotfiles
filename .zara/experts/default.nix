{ pkgs }:

let
  emacs = pkgs.callPackage ./emacs/kb/default.nix { };
  library = pkgs.runCommand "dotfiles-zara-expert-library"
    {
      src = ../..;
      nativeBuildInputs = [
        pkgs.swi-prolog
        pkgs.bash
        pkgs.nix
        pkgs.sbcl
        pkgs.emacs-nox
      ];
    }
    ''
      set -eu
      cp -R "$src" source
      chmod -R u+w source
      cd source

      swipl -q -f none -s .zara/experts/git/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/home-manager/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/dotfiles/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/zara/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/sysadmin/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/bluetooth-audio/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/javascript/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/typescript/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/java/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/kotlin/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/bash/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/nix/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/prolog/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/python/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/nim/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/lisp/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/common-lisp/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/emacs-lisp/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/style/tests/expert-tests.pl
      swipl -q -f none -s .zara/experts/mouse-locator/tests/expert-tests.pl

      bash -n .zara/experts/bash/tests/fixtures/valid.sh
      export NIX_STATE_DIR="$TMPDIR/nix-state"
      mkdir -p "$NIX_STATE_DIR"
      nix-instantiate --parse .zara/experts/nix/tests/fixtures/valid.nix >/dev/null

      sbcl --noinform --disable-debugger \
        --script .zara/experts/common-lisp/tests/reader-check.lisp \
        .zara/experts/common-lisp/tests/fixtures/valid.lisp
      if sbcl --noinform --disable-debugger \
          --script .zara/experts/common-lisp/tests/reader-check.lisp \
          .zara/experts/common-lisp/tests/fixtures/missing-paren.lisp; then
        echo "broken Common Lisp fixture unexpectedly parsed" >&2
        exit 1
      fi

      export HOME="$TMPDIR/home"
      mkdir -p "$HOME"
      ZARA_ELISP_FIXTURE=.zara/experts/emacs-lisp/tests/fixtures/valid.el \
        emacs --batch -Q -l .zara/experts/emacs-lisp/tests/reader-check.el
      if ZARA_ELISP_FIXTURE=.zara/experts/emacs-lisp/tests/fixtures/missing-paren.el \
          emacs --batch -Q -l .zara/experts/emacs-lisp/tests/reader-check.el; then
        echo "broken Emacs Lisp fixture unexpectedly parsed" >&2
        exit 1
      fi
      emacs --batch -Q --eval \
        '(progn (setq byte-compile-error-on-warn t) (byte-compile-file ".zara/experts/emacs-lisp/tests/fixtures/valid.el"))'

      mkdir -p "$out/share/zara/dotfiles/.prolog"
      cp -R .zara "$out/share/zara/dotfiles/.zara"
      cp -R .prolog/kb "$out/share/zara/dotfiles/.prolog/kb"
    '';
  cliData = pkgs.runCommand "zara-expert-cli-data" { } ''
    set -eu
    dest="$out/share/zara/dotfiles"
    mkdir -p "$dest/.zara" "$dest/.prolog/kb"
    cp -R ${../../.zara}/. "$dest/.zara/"
    cp -R ${../../.prolog/kb}/. "$dest/.prolog/kb/"
    chmod -R u+w "$dest"
  '';
  cli = pkgs.writeShellApplication {
    name = "zara-expert";
    runtimeInputs = [
      pkgs.swi-prolog
      pkgs.bash
      pkgs.coreutils
    ];
    text = ''
      exec ${pkgs.swi-prolog}/bin/swipl -q -t halt "${cliData}/share/zara/dotfiles/.zara/experts/bin/zara_expert.pl" -- "$@"
    '';
  };
  cliCheck = pkgs.runCommand "zara-expert-cli-check"
    {
      nativeBuildInputs = [
        pkgs.bash
        pkgs.coreutils
        pkgs.gnugrep
        pkgs.swi-prolog
      ];
    }
    ''
      set -eu
      export HOME="$TMPDIR/home"
      mkdir -p "$HOME"
      export NO_COLOR=1
      ZARA_EXPERT_BIN="${cli}/bin/zara-expert" bash ${./tests/cli-tests.sh} > "$out"
    '';
in
{
  inherit emacs library cli cliCheck;
}

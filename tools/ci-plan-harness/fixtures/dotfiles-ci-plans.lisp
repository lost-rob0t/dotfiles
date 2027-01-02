;;; dotfiles-ci-plans.lisp — CI plan catalog derived from the dotfiles
;;; .github/workflows path filters (local commands, multi-objective metadata).

(in-package #:symbolic-ai-multi-objective)

(defparameter *dotfiles-ci-plan-specs*
  (list
   (list "plan" "android-emacs"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("android/**"
                   "emacs/profiles.org"
                   "bootstrap-termux.org"
                   "bootstrap-termux.sh"
                   ".doom.d/android.org"
                   ".emacs-profiles.el"
                   ".github/workflows/android-emacs.yml")
           :commands ("python3 -m unittest discover -s android/tests -p 'test_*.py' -v")
           :coverage 95 :cost 120 :risk 2 :enabled 1 :requires ("python3")))
   (list "plan" "nix"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("nix/**" "flake.nix" "flake.lock"
                   "tests/nix-deprecations.sh" "tests/starintel-tunnel.sh"
                   "tests/llm-log-expert-consumer.sh" "tests/screen-capture.sh"
                   "tests/home-manager-updater.sh" "tests/variety-home-manager.sh"
                   "tests/skill-sync.sh" "tests/gpt-todos-sync.sh"
                   "tests/org-logseq-sync.sh" "tests/brave-mcp.py"
                   "tests/opencode.py" ".github/workflows/nix.yml")
           :commands ("bash tests/nix-deprecations.sh")
           :coverage 90 :cost 300 :risk 3 :enabled 1 :requires ("bash")))
   (list "plan" "llm-log-qtile"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs (".config/qtile/**"
                   "nix/home-manager/mods/llm.nix"
                   "nix/home-manager/mods/starintel-llm-harness.*"
                   "tests/starintel-llm-harness.py"
                   "tests/llm-log-quota-consumer.*"
                   ".github/workflows/llm-log-qtile.yml")
           :commands ("python3 tests/starintel-llm-harness.py")
           :coverage 85 :cost 60 :risk 1 :enabled 1 :requires ("python3")))
   (list "plan" "kb-roam"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs (".github/workflows/kb-roam.yml"
                   "lisp/wiki/kb-roam.el" "lisp/wiki/roam-censor.pl"
                   "lisp/wiki/assets/roam.css" "scripts/kb-ingest"
                   "scripts/opencode-session-to-org" "scripts/roam-censor"
                   "scripts/roam-publish" "scripts/check-roam-publish"
                   "tests/kb-roam.sh" "nix/home-manager/mods/kb-roam.nix"
                   "nix/home-manager/files/opencode-agents/**")
           :commands ("bash tests/kb-roam.sh")
           :coverage 80 :cost 90 :risk 2 :enabled 1 :requires ("bash")))
   (list "plan" "prolog-rlm-tool"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("lisp/llm/ai-prolog-rlm.el"
                   "lisp/llm/prolog-rlm-bridge.pl"
                   "lisp/llm/ai-prolog-rlm-test.el"
                   "lisp/llm/ai-init.el"
                   ".github/scripts/check-prolog-rlm-bridge.sh"
                   ".github/workflows/prolog-rlm-tool.yml")
           :commands ("bash .github/scripts/check-prolog-rlm-bridge.sh")
           :coverage 75 :cost 30 :risk 1 :enabled 1 :requires ("bash")))
   (list "plan" "termux-client"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("bootstrap-termux.*"
                   "scripts/termux-starintel-client*"
                   "tests/termux-client.py"
                   "nix/packages/starintel-admin/**"
                   ".github/workflows/termux-client.yml")
           :commands ("python3 tests/termux-client.py")
           :coverage 70 :cost 40 :risk 1 :enabled 1 :requires ("python3")))
   (list "plan" "termux-couchdb"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("scripts/termux-couchdb-proof*"
                   "tests/termux-couchdb.py"
                   ".github/workflows/termux-couchdb.yml")
           :commands ("python3 tests/termux-couchdb.py")
           :coverage 60 :cost 20 :risk 1 :enabled 1 :requires ("python3")))
   (list "plan" "zara-workflows"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs (".github/workflows/zara-workflows.yml"
                   "tests/zara-workflows.sh" "tests/zara-dev.sh"
                   "tests/zara-lyria.py" "tests/zara-android-template.sh"
                   "nix/home-manager/mods/default.nix"
                   "nix/home-manager/mods/zara.nix"
                   "nix/home-manager/mods/zara-workflows.nix"
                   "nix/home-manager/systems/desktop/home.nix"
                   "flake.nix" "flake.lock"
                   "nix/home-manager/files/zarathushtra/**"
                   ".config/zarathushtra/**"
                   "nix/nixos/systems/flake/networking.nix"
                   "zara-template.properties" "docs/wiki/zara.org"
                   "docs/wiki/zara-android-automation.org"
                   "docs/wiki/index.org")
           :commands ("bash tests/zara-workflows.sh")
           :coverage 85 :cost 80 :risk 2 :enabled 1 :requires ("bash")))
   (list "plan" "docs-literate"
         '(:goal "dotfiles"
           :workdir "/home/unseen/.dotfiles/"
           :globs ("docs/**" "README.org" "scripts/*.org")
           :commands ("bash scripts/check-literate-sync")
           :coverage 50 :cost 15 :risk 1 :enabled 1 :requires ("bash")))))

(defparameter *dotfiles-ci-metadata*
  (list
   (list "capability" "bash" '(:available 1))
   (list "capability" "python3" '(:available 1))
   (list "objective" "obj-hits"
         '(:goal "dotfiles" :metric "hits" :direction "maximize" :weight 0.4))
   (list "objective" "obj-cost"
         '(:goal "dotfiles" :metric "cost" :direction "minimize" :weight 0.25))
   (list "objective" "obj-risk"
         '(:goal "dotfiles" :metric "risk" :direction "minimize" :weight 0.2))
   (list "objective" "obj-coverage"
         '(:goal "dotfiles" :metric "coverage" :direction "maximize" :weight 0.15))
   (list "policy" "policy-cost-budget"
         '(:goal "dotfiles" :metric "cost" :kind "max" :limit 600 :reason "ci-budget"))
   (list "policy" "policy-risk-cap"
         '(:goal "dotfiles" :metric "risk" :kind "max" :limit 5 :reason "risk-cap"))))

(defun seed-dotfiles-catalog (kb)
  "Seed KB with the dotfiles CI plan catalog (returns count of facts)."
  (kb-put-facts kb (append *dotfiles-ci-plan-specs* *dotfiles-ci-metadata*)))

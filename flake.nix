{
  description = "NixOS configuration and installer for logos";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # Keep the compatibility packages below on the last working nixpkgs
    # revision until their upstreams support current nixos-unstable.
    nixpkgs-compat.url = "github:NixOS/nixpkgs/e158d9ed9b51c98974c5e66e1ba1c9e0255fecaa";
    disko = {
      url = "github:nix-community/disko/latest";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-auto-research = {
      url = "github:lost-rob0t/emacs-auto-research/8f69c306a07bbf63998755ee6d5d759913289168";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    skills = {
      # Forgejo is the primary remote (github is a mirror); fetch directly
      # from git.starintel.actor like the agentprolog input.
      url = "git+https://git.starintel.actor/nsaspy/skills";
    };
    websearch-mcp = {
      # Public Forgejo repo; anonymous HTTPS fetch like the skills input.
      # Meta web search (SearXNG + YaCy + Brave) CLI + stdio MCP server.
      url = "git+https://git.starintel.actor/nsaspy/websearch-mcp";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    chatgpt-desktop = {
      url = "github:lost-rob0t/chatgpt-desktop";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    zara = {
      # Canonical Forgejo repo (anonymous HTTPS fetch like the skills input);
      # rev-pinned to master (runner-env CI fix, #642).
      url = "git+https://git.starintel.actor/nsaspy/zara?ref=master&rev=61ead63d6af867cba3b2c09e3ed3ae2a7476418c";
      # Zara vendors its MCP v2 python stack (httpx2/httpcore2); following this
      # repo's newer nixpkgs made nixpkgs' own httpx2 collide with the vendored
      # build inside zara's python env. Build zara against its locked nixpkgs,
      # which is exactly the configuration zara's CI validates.
    };
    qwen3-tts = {
      url = "github:lost-rob0t/Qwen3-TTS_server";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    zara-plugins = {
      url = "github:lost-rob0t/zara-plugins/149b5bff358037e3c4b277a2f664dd2d6f066f58";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    bixby-studio = {
      url = "github:lost-rob0t/bixby-studio";
      inputs.nixpkgs.follows = "nixpkgs-compat";
    };
    mousetrap = {
      url = "github:lost-rob0t/Mousetrap";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    agentprolog = {
      # Canonical Forgejo host (the GitHub remote is the mirror). The lock pins
      # the exact reviewed rev; update deliberately like any other input.
      url = "git+https://git.starintel.actor/nsaspy/agentProlog";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-compat,
      disko,
      home-manager,
      emacs-auto-research,
      skills,
      websearch-mcp,
      chatgpt-desktop,
      zara,
      qwen3-tts,
      zara-plugins,
      bixby-studio,
      mousetrap,
      agentprolog,
    }:
    let
      system = "x86_64-linux";
      lib = nixpkgs.lib;
      # Overlays shared by the standalone profiles below AND the NixOS hosts
      # (hosts get them through specialArgs -> nixpkgs.overlays; without them
      # logos evaluated raw nixpkgs and died on the removed brave attr).
      sharedOverlays = [
        # Brave was removed from nixos-unstable on 2026-11-03 (no committers
        # to unblock security issues); we maintain the binary repack
        # ourselves under nix/packages/brave. Bump it with its update.sh.
        # codex override dropped 2026-11-25: nixpkgs' 0.167.0 workaround
        # (missing zstd/aws-lc pkg-config probe inputs) is fixed upstream in
        # 0.171.0's vendored crate build; upstream now comes from the cache.
        (final: prev: {
            brave = final.callPackage ./nix/packages/brave { };
          })
          # Two ActivityWatch fixes against the current nixpkgs pin:
          # 1. nixpkgs bumped peewee to 4.x but aw-core still requires
          #    peewee==3.*; pin aw-core back to peewee_3.
          # 2. aw-qt passes "--suffix PATH : ..." as one makeWrapperArgs
          #    element; the binary wrapper generator needs separate argv
          #    items or it fails with "Unknown argument --suffix".
          (final: prev: {
            python314 = prev.python314.override (old: {
              packageOverrides = prev.lib.composeExtensions
                (old.packageOverrides or (_: prev': { }))
                (pyFinal: pyPrev: {
                  aw-core = pyPrev.aw-core.overridePythonAttrs (oldAttrs: {
                    propagatedBuildInputs = map
                      (p: if p.pname or null == "peewee" then pyFinal.peewee_3 else p)
                      oldAttrs.propagatedBuildInputs;
                  });
                });
            });
            activitywatch = prev.activitywatch.override {
              aw-qt = prev.aw-qt.overrideAttrs (old: {
                makeWrapperArgs = [
                  "--suffix"
                  "PATH"
                  ":"
                  (prev.lib.makeBinPath [ prev.xdg-utils ])
                ];
              });
            };
          })
        ];
      pkgs = import nixpkgs {
        inherit system;
        config.allowUnfree = true;
        overlays = sharedOverlays;
      };
      prologMcp = pkgs.callPackage ./nix/packages/prolog-mcp.nix { };
      braveMcp = pkgs.callPackage ./nix/packages/brave-mcp { };
      starintelAdmin = pkgs.callPackage ./nix/packages/starintel-admin { };
      zaraExperts = import ./.zara/experts { inherit pkgs; };

      sharedArgs = {
        inherit self disko sharedOverlays;
      };
      homeArgs = {
        inherit self;
        inputs = self.inputs;
        outputs = self.outputs;
      };

      installLogos = pkgs.writeShellApplication {
        name = "install-logos";
        runtimeInputs = [
          disko.packages.${system}.disko-install
          pkgs.coreutils
          pkgs.gnugrep
          pkgs.gnused
          pkgs.jq
          pkgs.openssl
          pkgs.util-linux
        ];
        text = ''
          export LOGOS_DEFAULT_FLAKE='${self.outPath}#logos'
          export LOGOS_SOURCE='${self.outPath}'
          export DISKO_INSTALL='${disko.packages.${system}.disko-install}/bin/disko-install'
          exec '${pkgs.bash}/bin/bash' '${./scripts/install-logos.sh}' "$@"
        '';
      };

      installLogosGui = pkgs.writeShellApplication {
        name = "install-logos-gui";
        runtimeInputs = [
          installLogos
          pkgs.coreutils
          pkgs.jq
          pkgs.lxqt.qterminal
          pkgs.util-linux
          pkgs.zenity
        ];
        text = ''
          export LOGOS_DEFAULT_FLAKE='${self.outPath}#logos'
          exec '${pkgs.bash}/bin/bash' '${./scripts/install-logos-gui.sh}' "$@"
        '';
      };

      logos = lib.nixosSystem {
        inherit system;
        specialArgs = sharedArgs;
        modules = [
          disko.nixosModules.disko
          home-manager.nixosModules.home-manager
          # The host's pkgs must see the same vendored/fixed packages as the
          # standalone profiles (raw nixpkgs no longer has brave at all).
          { nixpkgs.overlays = sharedOverlays; }
          {
            home-manager.useGlobalPkgs = true;
            home-manager.useUserPackages = true;
            home-manager.extraSpecialArgs = homeArgs;
            home-manager.users.unseen = import ./nix/home-manager/systems/logos/home.nix;
          }
          ./nix/nixos/hosts/logos
        ];
      };

      logosIso = lib.nixosSystem {
        inherit system;
        specialArgs = sharedArgs;
        modules = [ ./nix/nixos/installer/logos-iso.nix ];
      };

      homeManagerModules = {
        nodeRed = import ./nix/home-manager/mods/node-red.nix;
      };

      homeConfigurations = {
        "unseen@logos" = home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          extraSpecialArgs = homeArgs;
          modules = [
            ./nix/home-manager/systems/logos/home.nix
          ];
        };
        "unseen@flake" = home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          extraSpecialArgs = homeArgs;
          modules = [
            ./nix/home-manager/systems/flake/home.nix
          ];
        };
        "unseen@desktop" = home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          extraSpecialArgs = homeArgs;
          modules = [
            ./nix/home-manager/systems/desktop/home.nix
          ];
        };
        "unseen@hunter02" = home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          extraSpecialArgs = homeArgs;
          modules = [
            ./nix/home-manager/systems/hunter02/home.nix
          ];
        };
      };

      flash-logos = pkgs.writeShellApplication {
        name = "flash-logos";
        runtimeInputs = with pkgs; [
          fzf
          util-linux
          jq
          coreutils
        ];
        text = builtins.readFile ./scripts/flash-logos.sh;
      };

      desktopHome = homeConfigurations."unseen@desktop";
      zaraPluginRegistry = (builtins.fromJSON (builtins.readFile "${zara-plugins}/plugins.json")).plugins;
      zaraPluginNames = map (entry: entry.name) zaraPluginRegistry;
      zaraAllPluginsCheck =
        assert desktopHome.config.zara.plugins.enableAll;
        assert lib.all (
          name: lib.elem zara-plugins.packages.${system}.${name} desktopHome.config.home.packages
        ) zaraPluginNames;
        assert lib.all (
          entry:
          builtins.hasAttr ".zarathushtra/plugins/${builtins.baseNameOf entry.entrypoint}" desktopHome.config.home.file
          && builtins.hasAttr ".config/zarathushtra/plugins/${entry.name}/lib" desktopHome.config.home.file
        ) zaraPluginRegistry;
        pkgs.runCommand "zara-all-plugins-check" { } ''
          test "${toString (builtins.length zaraPluginNames)}" -gt 0
          touch "$out"
        '';
      aiClientThemeCheck =
        assert !builtins.hasAttr ".codex/config.toml" desktopHome.config.home.file;
        assert !builtins.hasAttr ".codex/config.yaml" desktopHome.config.home.file;
        assert desktopHome.config.programs.opencode.enable;
        assert desktopHome.config.programs.opencode.package.version == pkgs.opencode.version;
        assert
          desktopHome.config.programs.opencode.package.passthru.promptSendWorkaround
          == "NixOS/nixpkgs#564101";
        assert desktopHome.config.programs.opencode.enableMcpIntegration;
        assert builtins.hasAttr "${desktopHome.config.xdg.configHome}/opencode/AGENTS.md"
          desktopHome.config.home.file;
        assert desktopHome.config.programs.opencode.tui == { };
        assert desktopHome.config.programs.opencode.cli.theme.name == "outrun";
        assert
          !builtins.hasAttr "${desktopHome.config.xdg.configHome}/opencode/tui.json" desktopHome.config.home.file;
        assert builtins.hasAttr "${desktopHome.config.xdg.configHome}/opencode/cli.json"
          desktopHome.config.home.file;
        assert builtins.hasAttr "opencodeLegacyDebris" desktopHome.config.home.activation;
        assert builtins.hasAttr "opencodeSkillsDebris" desktopHome.config.home.activation;
        # The formerly stranded skills (ported in skills 4b51593e) plus the new
        # project-resume registration must be installed as managed home.file
        # entries through the pinned skills input (asserted below on the
        # install surface itself — programs.opencode.skills option-value
        # probing proved flaky across evaluation contexts).
        assert builtins.all
          (name:
            builtins.hasAttr "${desktopHome.config.xdg.configHome}/opencode/skills/${name}"
            desktopHome.config.home.file
          )
          [
            "a0-live-debug"
            "node-red-starintel"
            "zara-phone-pair"
            "project-resume"
          ];
        assert
          desktopHome.config.programs.opencode.settings.provider.openai.options.baseURL
          == "http://127.0.0.1:8787/openai/v1";
        assert desktopHome.config.programs.codex.enable;
        assert !desktopHome.config.programs.codex.enableMcpIntegration;
        assert desktopHome.config.programs.codex.package.version == pkgs.codex.version;
        assert builtins.hasAttr ".codex/AGENTS.md" desktopHome.config.home.file;
        assert builtins.hasAttr ".codex/hooks.json" desktopHome.config.home.file;
        assert lib.any (package: lib.getName package == "prolog-verify") desktopHome.config.home.packages;
        assert desktopHome.config.programs.chatgpt-desktop.enable;
        pkgs.runCommand "ai-client-theme-check"
          {
            nativeBuildInputs = [ pkgs.jq ];
            opencodeTheme =
              desktopHome.config.home.file."${desktopHome.config.xdg.configHome}/opencode/themes/outrun.json".source;
            opencodeCli =
              desktopHome.config.home.file."${desktopHome.config.xdg.configHome}/opencode/cli.json".source;
            codexTheme = desktopHome.config.home.file.".codex/themes/outrun.tmTheme".source;
            chatgptTheme = desktopHome.config.home.file.".codex/themes/outrun-desktop.json".source;
            globalAgents = desktopHome.config.home.file.".codex/AGENTS.md".source;
            opencodeAgents =
              desktopHome.config.home.file."${desktopHome.config.xdg.configHome}/opencode/AGENTS.md".source;
            codexHooks = desktopHome.config.home.file.".codex/hooks.json".source;
          }
          ''
            jq -e '
              .defs.deepBackground == "#170c32" and
              .defs.background == "#202146" and
              .defs.pink == "#f6019d" and
              .defs.cyan == "#2de2e6" and
              .theme.primary == "pink" and
              .theme.background == "deepBackground"
            ' "$opencodeTheme" >/dev/null

            jq -e '
              ."$schema" == "https://opencode.ai/v2/cli.json" and
              .theme.name == "outrun" and
              .diffs.wrap == "word" and
              .session.sidebar == "auto" and
              .session.scrollbar == false and
              .session.thinking == "hide" and
              .animations == true
            ' "$opencodeCli" >/dev/null

            grep -Fq '<string>#170c32</string>' "$codexTheme"
            grep -Fq '<string>#f6019d</string>' "$codexTheme"
            grep -Fq '<string>#2de2e6</string>' "$codexTheme"

            jq -e '
              .appearanceTheme == "dark" and
              .appearanceDarkChromeTheme.surface == "#170c32" and
              .appearanceDarkChromeTheme.accent == "#f6019d" and
              .appearanceDarkChromeTheme.ink == "#f3f4f5" and
              .appearanceDarkChromeTheme.semanticColors.diffAdded == "#62ff00" and
              .appearanceDarkChromeTheme.semanticColors.diffRemoved == "#dd546e"
            ' "$chatgptTheme" >/dev/null

            cmp "$globalAgents" "$opencodeAgents"
            grep -Fq 'prolog-verify check' "$globalAgents"
            grep -Fq 'prolog-verify brave' "$globalAgents"
            grep -Fq '## Code cleanup' "$globalAgents"
            jq -e '
              .hooks.SessionStart[0].hooks[0].command | endswith("/bin/prolog-verify hook-session-start")
            ' "$codexHooks" >/dev/null
            jq -e '
              .hooks.Stop[0].hooks[0].command | endswith("/bin/prolog-verify hook-stop")
            ' "$codexHooks" >/dev/null

            touch "$out"
          '';
      starintelAdminCheck =
        assert lib.elem starintelAdmin desktopHome.config.home.packages;
        pkgs.runCommand "starintel-admin-check"
          {
            nativeBuildInputs = [
              pkgs.bash
              pkgs.coreutils
              pkgs.curl
              pkgs.jq
              pkgs.openssl
              starintelAdmin
            ];
          }
          ''
            starintel-admin --help > help.txt
            grep -Fq 'dashboard' help.txt
            grep -Fq 'user list' help.txt
            grep -Fq 'dataset public' help.txt
            grep -Fq 'documents tenant' help.txt
            cp -R ${./nix/packages/starintel-admin} source
            chmod -R u+w source
            substituteInPlace source/tests/admin-cli.sh \
              --replace-fail '#!/usr/bin/env bash' '#!${pkgs.bash}/bin/bash'
            bash source/tests/admin-cli.sh
            touch "$out"
          '';
      codexConfigPatchCheck =
        let
          python = pkgs.python3.withPackages (pythonPackages: [ pythonPackages.tomlkit ]);
          fixture = pkgs.writeText "codex-config-fixture.toml" ''
            # Existing user configuration must survive theme updates.
            model = "gpt-test"

            [projects."/tmp/example"]
            trust_level = "trusted"
          '';
          patch = pkgs.writeText "codex-config-patch.json" ''
            {
              "desktop": {
                "appearanceTheme": "dark",
                "appearanceDarkChromeTheme": {
                  "accent": "#f6019d",
                  "contrast": 64,
                  "fonts": { "code": "Hack Nerd Font", "ui": "Noto Sans" },
                  "ink": "#f3f4f5",
                  "opaqueWindows": false,
                  "semanticColors": {
                    "diffAdded": "#62ff00",
                    "diffRemoved": "#dd546e",
                    "skill": "#2de2e6"
                  },
                  "surface": "#170c32"
                }
              },
              "tui": { "theme": "outrun" }
            }
          '';
        in
        pkgs.runCommand "codex-config-patch-check" { nativeBuildInputs = [ python ]; } ''
          install -m 600 ${fixture} config.toml
          python3 ${./nix/home-manager/files/apply-codex-config.py} config.toml ${patch}

          grep -Fq '# Existing user configuration must survive theme updates.' config.toml
          grep -Fq 'model = "gpt-test"' config.toml
          grep -Fq 'trust_level = "trusted"' config.toml
          grep -Fq 'appearanceTheme = "dark"' config.toml
          grep -Fq 'theme = "outrun"' config.toml

          cp config.toml first-pass.toml
          python3 ${./nix/home-manager/files/apply-codex-config.py} config.toml ${patch}
          cmp first-pass.toml config.toml
          touch "$out"
        '';
      opencodeCommandsCheck = import ./tests/opencode-commands.nix {
        inherit
          home-manager
          lib
          pkgs
          ;
        inputs = { inherit skills; };
      };

      rmguardClassifierCheck = pkgs.runCommand "rmguard-classifier-check"
        {
          nativeBuildInputs = [ pkgs.nodejs ];
          plugin = ./opencode/plugins/rmguard/index.ts;
          harness = ./tests/rmguard-classifier.mjs;
        }
        ''
          cp "$plugin" plugin.mjs
          cp "$harness" harness.mjs
          node harness.mjs
          touch "$out"
        '';

      agentworktreeClassifierCheck = pkgs.runCommand "agentworktree-classifier-check"
        {
          # git is a build input because the harness classifies against a
          # real throwaway repo with a linked worktree, not a mocked git.
          nativeBuildInputs = [ pkgs.nodejs pkgs.git ];
          plugin = ./opencode/plugins/agentworktree/index.ts;
          harness = ./tests/agentworktree-classifier.mjs;
        }
        ''
          cp "$plugin" plugin.mjs
          cp "$harness" harness.mjs
          node harness.mjs
          touch "$out"
        '';
    in
    {
      nixosConfigurations = {
        inherit logos;
        logos-iso = logosIso;
      };

      inherit homeConfigurations homeManagerModules;

      packages.${system} = {
        default = logos.config.system.build.toplevel;
        logos = logos.config.system.build.toplevel;
        logos-iso = logosIso.config.system.build.isoImage;
        install-logos = installLogos;
        install-logos-gui = installLogosGui;
        prolog-mcp = prologMcp;
        brave-mcp = braveMcp;
        starintel-admin = starintelAdmin;
        zara-emacs-expert = zaraExperts.emacs;
        zara-expert = zaraExperts.cli;
        zara-expert-library = zaraExperts.library;
        inherit flash-logos;
        unseen-home = homeConfigurations."unseen@logos".activationPackage;
      };

      apps.${system} = {
        install-logos = {
          type = "app";
          program = "${installLogos}/bin/install-logos";
        };
        install-logos-gui = {
          type = "app";
          program = "${installLogosGui}/bin/install-logos-gui";
        };
      };

      checks.${system} = {
        logos = logos.config.system.build.toplevel;
        install-logos = installLogos;
        prolog-mcp = prologMcp;
        brave-mcp = braveMcp;
        brave-goggles = pkgs.runCommand "brave-goggles-check"
          {
            nativeBuildInputs = [
              pkgs.bash
              pkgs.coreutils
              pkgs.gnugrep
            ];
          }
          ''
            DOTFILES_ROOT=${./.} bash ${./tests/brave-goggles.sh} >$out
          '';
        unseen-home = homeConfigurations."unseen@logos".activationPackage;
        unseen-flake-home = homeConfigurations."unseen@flake".activationPackage;
        unseen-desktop-home = homeConfigurations."unseen@desktop".activationPackage;
        unseen-hunter02-home = homeConfigurations."unseen@hunter02".activationPackage;
        ai-client-theme = aiClientThemeCheck;
        chatgpt-desktop-launcher = import ./tests/chatgpt-desktop.nix {
          inherit home-manager lib pkgs;
        };
        codex-config-patch = codexConfigPatchCheck;
        opencode-commands = opencodeCommandsCheck;
        rmguard-classifier = rmguardClassifierCheck;
        agentworktree-classifier = agentworktreeClassifierCheck;
        opencode-prolog = import ./tests/opencode-prolog.nix {
          inherit home-manager lib pkgs;
          inputs = { inherit skills; };
        };
        starintel-admin = starintelAdminCheck;
        zara-server = import ./tests/zara-server.nix { inherit homeConfigurations lib pkgs; };
        starintel-recycle-cleanup = import ./tests/starintel-recycle-cleanup.nix {
          inherit homeConfigurations lib pkgs;
        };
        zara-all-plugins = zaraAllPluginsCheck;
        zara-emacs-expert = zaraExperts.emacs;
        zara-expert-cli = zaraExperts.cliCheck;
        zara-expert-library = zaraExperts.library;
      };

      hydraJobs.${system} = {
        checks = self.checks.${system};
        images.logos-iso = self.packages.${system}.logos-iso;
      };

      formatter.${system} = pkgs.nixfmt-rfc-style;
    };
}

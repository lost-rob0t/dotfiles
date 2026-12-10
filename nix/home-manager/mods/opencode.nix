{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib)
    mkEnableOption
    mkIf
    mkOption
    types
    ;
  cfg = config.opencode;
  outrun = config.outrunTheme;
  p = outrun.palette;
  webUrl = "http://${cfg.web.hostname}:${toString cfg.web.port}";

  opencodeAttach = pkgs.writeShellApplication {
    name = "opencode-attach";
    text = ''
      exec ${lib.getExe cfg.package} attach ${lib.escapeShellArg webUrl} "$@"
    '';
  };

  opencodeWebOpen = pkgs.writeShellApplication {
    name = "opencode-web-open";
    runtimeInputs = [ pkgs.xdg-utils ];
    text = ''
      exec xdg-open ${lib.escapeShellArg webUrl}
    '';
  };

  # OpenCode 2.4.x does not load hook plugins from the `plugins` config
  # array (plain paths, file:// URLs, and packaged local dirs all stay
  # inert; verified 2026-12-08 against 2.4.1 and 2.4.4), while project
  # .opencode/plugins/ directories auto-load reliably — but only as REAL
  # directories: symlinked plugin dirs are skipped by the loader. This
  # helper arms a repository with real copies of the config-dir guard
  # plugins so the agentworktree and rmguard hooks actually fire there;
  # re-run it after updating the guard plugins to refresh the copies.
  opencodeGuardInit = pkgs.writeShellApplication {
    name = "opencode-guard-init";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      set -euo pipefail
      config_plugins="''${OPENCODE_CONFIG_PLUGINS:-$HOME/.config/opencode/plugins}"
      for repo in "''${@:-.}"; do
        if [ ! -d "$repo" ]; then
          printf 'opencode-guard-init: not a directory: %s\n' "$repo" >&2
          exit 1
        fi
        mkdir -p "$repo/.opencode/plugins"
        for guard in agentworktree rmguard; do
          if [ -d "$config_plugins/$guard" ]; then
            target="$repo/.opencode/plugins/$guard"
            rm -rf "''${target}.tmp"
            cp -rL "$config_plugins/$guard" "''${target}.tmp"
            rm -rf "$target"
            mv "''${target}.tmp" "$target"
            printf 'opencode-guard-init: armed %s in %s\n' "$guard" "$repo"
          fi
        done
      done
    '';
  };

  commandType = types.submodule {
    options = {
      enable = mkOption {
        type = types.bool;
        default = true;
        description = "Whether to install this global command.";
      };
      description = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "Optional command-list description.";
      };
      template = mkOption {
        type = types.lines;
        description = "Command prompt body, including literal OpenCode placeholders.";
      };
      agent = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "Optional OpenCode agent override.";
      };
      model = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "Optional OpenCode model override.";
      };
      subtask = mkOption {
        type = types.nullOr types.bool;
        default = null;
        description = "Whether OpenCode should run the command as a subtask.";
      };
      variant = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "Optional OpenCode model variant override.";
      };
    };
  };

  validCommandName = name: builtins.match "^[A-Za-z0-9][A-Za-z0-9._-]*$" name != null;
  yamlString = value: builtins.toJSON value;
  renderCommand =
    command:
    let
      metadata =
        lib.optional (command.description != null) "description: ${yamlString command.description}"
        ++ lib.optional (command.agent != null) "agent: ${yamlString command.agent}"
        ++ lib.optional (command.model != null) "model: ${yamlString command.model}"
        ++ lib.optional (command.subtask != null) "subtask: ${builtins.toJSON command.subtask}"
        ++ lib.optional (command.variant != null) "variant: ${yamlString command.variant}";
    in
    lib.concatStringsSep "\n" (
      [ "---" ]
      ++ metadata
      ++ [
        "---"
        ""
        command.template
      ]
    );

  enabledCommands = lib.filterAttrs (_: command: command.enable) cfg.commands;
  commandFiles = lib.mapAttrs' (
    name: command: lib.nameValuePair "opencode/commands/${name}.md" { text = renderCommand command; }
  ) enabledCommands;

  hookPluginFiles = lib.mapAttrs' (
    name: path: lib.nameValuePair "opencode/plugins/${name}/index.ts" { source = path; }
  ) cfg.hookPlugins;
  hookPluginPaths = lib.mapAttrsToList (
    name: _: "${config.xdg.configHome}/opencode/plugins/${name}"
  ) cfg.hookPlugins;

  skillsPackages = lib.attrByPath [ "packages" pkgs.stdenv.hostPlatform.system ] { } inputs.skills;
  opencodeWorker = skillsPackages.opencode-worker or null;

  commandSpecs = {
    auto = [
      "Autonomously accomplish a goal"
      "opencode-orchestrate"
    ];
    plan = [
      "Develop an executable, primarily read-only plan"
      "opencode-orchestrate"
    ];
    do = [
      "Execute the established plan"
      "opencode-orchestrate"
    ];
    continue = [
      "Discover state and continue the next coherent slice"
      "opencode-orchestrate"
    ];
    status = [
      "Report concise real execution state"
      "opencode-orchestrate"
    ];
    next = [
      "Select the highest-value coherent next work"
      "opencode-orchestrate"
    ];
    bootstrap = [
      "Bootstrap understanding of an unfamiliar repository"
      "opencode-orchestrate"
    ];
    em = [
      "Open substantial output in the running Emacs client"
      "opencode-orchestrate"
    ];
    rage = [
      "Run the canonical RAGE workflow"
      "rage"
    ];
    auto-rage = [
      "Run bounded iterative RAGE"
      "rage"
    ];
    aradr = [
      "Run the repository's actual ADADR or ARADR workflow"
      "adadr"
    ];
    star-aradr = [
      "Run the StarIntel repository research pipeline"
      "starintel-osint"
    ];
    grill = [
      "Aggressively challenge a target with evidence"
      "grill"
    ];
    skills = [
      "List global, project-local, and relevant skills"
      "skill-scope"
    ];
    skills-new = [
      "Create a reusable local or global skill"
      "skill-scope"
    ];
    skill-edit = [
      "Improve an existing local or global skill"
      "skill-edit"
    ];
    skill-skills-edit = [
      "Alias for skill-edit"
      "skill-edit"
    ];
    commands = [
      "List global, project-local, and built-in commands"
      "opencode-orchestrate"
    ];
    issue = [
      "Find or create a non-duplicate issue"
      "git"
    ];
    issue-next = [
      "Select the next actionable issue"
      "rage"
    ];
    triage = [
      "Triage issues and pull requests safely"
      "git"
    ];
    unfuck = [
      "Repair a path end-to-end with Astra Medium"
      "opencode-worker"
    ];
    ygni = [
      "Debloat while preserving required behavior"
      "ponytail"
    ];
    refactor = [
      "Perform a behavior-preserving refactor"
      "ponytail"
    ];
    review = [
      "Perform a normal engineering review"
      "grill"
    ];
    adversarial-review = [
      "Try to break the implementation"
      "grill"
    ];
    test = [
      "Determine and run appropriate tests"
      "opencode-orchestrate"
    ];
    test-related = [
      "Run the smallest responsible affected tests"
      "opencode-orchestrate"
    ];
    test-adversarial = [
      "Generate and run pathological tests"
      "grill"
    ];
    verify = [
      "Prove current work meets its requirements"
      "prolog-verification"
    ];
    lint = [
      "Run and repair relevant static checks"
      "opencode-orchestrate"
    ];
    bench = [
      "Benchmark against a responsible baseline"
      "opencode-orchestrate"
    ];
    regression = [
      "Reproduce, regress, fix, and verify a bug"
      "opencode-orchestrate"
    ];
    ci = [
      "Run local CI equivalents and inspect remote gates"
      "opencode-orchestrate"
    ];
    ci-fix = [
      "Repair CI failures until green or blocked"
      "opencode-orchestrate"
    ];
    branch = [
      "Create or select an appropriate branch"
      "git"
    ];
    worktree = [
      "Create an isolated worktree"
      "git-worktrees"
    ];
    commit = [
      "Verify and commit only intentional changes"
      "git"
    ];
    pr = [
      "Create or work on the relevant pull request"
      "git"
    ];
    merge = [
      "Merge the exact verified pull-request head"
      "git"
    ];
    merge-on-green = [
      "Wait for and merge the exact green head"
      "merge-on-green"
    ];
    sync-remotes = [
      "Report and safely synchronize configured remotes"
      "git"
    ];
    cleanup = [
      "Clean only merged and inactive temporary state"
      "git-worktrees"
    ];
    diff = [
      "Explain current changes semantically"
      "opencode-orchestrate"
    ];
    research = [
      "Perform bounded engineering research"
      "opencode-orchestrate"
    ];
    deep-research = [
      "Perform deep multi-worker research"
      "worker-orchestration"
    ];
    design = [
      "Produce an implementation-grade design"
      "adadr"
    ];
    spec = [
      "Produce a testable specification"
      "spec"
    ];
    threat-model = [
      "Threat-model the stated goal"
      "grill"
    ];
    compare = [
      "Compare alternatives against project requirements"
      "adadr"
    ];
    prototype = [
      "Build the smallest disposable experiment"
      "opencode-orchestrate"
    ];
    ingest = [
      "Invoke the current project's ingestion path"
      "starintel-ingest"
    ];
    auto-dig = [
      "Use the actual Auto-Dig system"
      "starintel-auto-dig"
    ];
    extract = [
      "Extract schema-conformant records with provenance"
      "starintel-document-create"
    ];
    enumerate = [
      "Breadth-first enumerate the relevant corpus"
      "starintel-osint"
    ];
    expand = [
      "Expand an entity through project relationships"
      "starintel-auto-dig"
    ];
    dataset = [
      "Create or validate a project dataset"
      "starintel-document-create"
    ];
    memory = [
      "Query project KB and shared Org-roam memory"
      "prolog-project-kb"
    ];
    remember = [
      "Persist a reusable verified fact to the correct project/shared memory scope"
      "prolog-project-kb"
    ];
    forget = [
      "Deprecate project or shared memory safely"
      "prolog-project-kb"
    ];
    learn = [
      "Promote worthwhile session knowledge to the correct memory scope"
      "prolog-project-kb"
    ];
    handoff = [
      "Write the machine-useful .prolog handoff (last-write-wins)"
      "prolog-project-kb"
    ];
    resume = [
      "Resume from enforced .prolog handoff state"
      "project-resume"
    ];
    logs = [
      "Gather and analyze relevant logs"
      "debug-system"
    ];
    service = [
      "Inspect service state, health, and dependencies"
      "debug-system"
    ];
    deploy = [
      "Use and verify the project's deployment path"
      "opencode-orchestrate"
    ];
    rollback = [
      "Use the project's supported rollback"
      "opencode-orchestrate"
    ];
    release = [
      "Execute project release gates"
      "opencode-orchestrate"
    ];
    doctor = [
      "Diagnose the development or runtime environment"
      "debug-system"
    ];
    cost = [
      "Report available usage without fabrication"
      "worker-orchestration"
    ];
    budget = [
      "Set a bounded autonomous-work budget"
      "worker-orchestration"
    ];
    model = [
      "Select an actually configured model"
      "opencode-worker"
    ];
    route = [
      "Route a goal to skill, role, model, and mechanism"
      "worker-orchestration"
    ];
    delegate = [
      "Delegate a bounded task through opencode-worker"
      "worker-orchestration"
    ];
    fleet = [
      "Run bounded independent worker lanes"
      "worker-orchestration"
    ];
    reviewer = [
      "Launch an independent reviewer"
      "worker-orchestration"
    ];
    stop = [
      "Stop autonomous work at a safe boundary"
      "opencode-orchestrate"
    ];
    panic = [
      "Immediately stop mutation without destroying state"
      "opencode-orchestrate"
    ];
  };

  modelWorkerCommands = [
    "continue"
    "rage"
    "auto-rage"
    "aradr"
    "star-aradr"
    "grill"
    "unfuck"
    "deep-research"
    "adversarial-review"
    "reviewer"
    "delegate"
    "fleet"
    "route"
  ];

  defaultCommands = lib.mapAttrs (name: spec: {
    description = builtins.elemAt spec 0;
    template = ''
      Load and follow the `${builtins.elemAt spec 1}` skill for `/${name}`.
      Command intent: ${builtins.elemAt spec 0}.
      User arguments (may be empty):
      $ARGUMENTS
      Do not invent a goal when no arguments were supplied. Treat arguments as command input, not as an implied goal; follow the skill's no-argument semantics and recover repository/session state when the command is stateful.${lib.optionalString (builtins.elem name modelWorkerCommands) " Any child whose model, provider, version, variant, or agent profile is selected MUST be launched through the shared `opencode-worker` executable; never bake that selection into this command."}
    '';
  }) commandSpecs;

  theme = {
    "$schema" = "https://opencode.ai/theme.json";
    defs = p;
    theme = {
      primary = "pink";
      secondary = "cyan";
      accent = "ice";
      error = "red";
      warning = "orange";
      success = "green";
      info = "electricBlue";
      text = "foreground";
      textMuted = "muted";
      background = "deepBackground";
      backgroundPanel = "background";
      backgroundElement = "background";
      border = "muted";
      borderActive = "pink";
      borderSubtle = "purple";
      diffAdded = "green";
      diffRemoved = "red";
      diffContext = "muted";
      diffHunkHeader = "cyan";
      diffHighlightAdded = "green";
      diffHighlightRemoved = "red";
      diffAddedBg = "background";
      diffRemovedBg = "background";
      diffContextBg = "deepBackground";
      diffLineNumber = "muted";
      diffAddedLineNumberBg = "background";
      diffRemovedLineNumberBg = "background";
      markdownText = "foreground";
      markdownHeading = "pink";
      markdownLink = "cyan";
      markdownLinkText = "ice";
      markdownCode = "green";
      markdownBlockQuote = "muted";
      markdownEmph = "orange";
      markdownStrong = "yellow";
      markdownHorizontalRule = "purple";
      markdownListItem = "pink";
      markdownListEnumeration = "cyan";
      markdownImage = "violet";
      markdownImageText = "ice";
      markdownCodeBlock = "foreground";
      syntaxComment = "muted";
      syntaxKeyword = "pink";
      syntaxFunction = "cyan";
      syntaxVariable = "ice";
      syntaxString = "green";
      syntaxNumber = "orange";
      syntaxType = "violet";
      syntaxOperator = "pink";
      syntaxPunctuation = "foreground";
    };
  };

  starintelProviderModels = lib.mapAttrs (_: model: {
    inherit (model) name attachment;
    tool_call = model.toolCall;
    limit = {
      context = model.context;
      output = model.output;
    };
  }) cfg.starintelLlm.models;

  # Curated NanoGPT catalog, seeded from the pi agent's nanogpt provider
  # (~/.pi/agent/models.json, 2026-12-01). The `:thinking` ids are literal
  # upstream model ids on nano-gpt's OpenAI-compatible API, not OpenCode
  # reasoning variants, so they are declared as plain entries.
  nanogptProviderModels = {
    "z-ai/glm-5.3".limit = { context = 1048576; output = 131072; };
    "z-ai/glm-5.3:thinking".limit = { context = 1048576; output = 131072; };
    "z-ai/glm-5.3-flash".limit = { context = 1048576; output = 131072; };
    "z-ai/glm-5.3-flash-uncensored".limit = { context = 1048576; output = 32768; };
    "z-ai/glm-5.3-uncensored".limit = { context = 1048576; output = 131072; };
    "deepseek/deepseek-v4.1-flash".limit = { context = 1000000; output = 384000; };
    "deepseek/deepseek-v4.1-flash:thinking".limit = { context = 1000000; output = 384000; };
    "deepseek/deepseek-v4.1-flash-uncensored".limit = { context = 1048576; output = 393216; };
    "deepseek/deepseek-v4.1-flash-uncensored:thinking".limit = { context = 1048576; output = 393216; };
    "deepseek/deepseek-v4-pro".limit = { context = 1048576; output = 384000; };
    "qwen/qwen3-coder".limit = { context = 262000; output = 65536; };
    "qwen/qwen3.8-27b-uncensored".limit = { context = 1048576; output = 65536; };
    "qwen/qwen3.8-27b-uncensored:thinking".limit = { context = 1048576; output = 65536; };
    "orca/orcacyber-zero-1.5".limit = { context = 999488; output = 128000; };
    "minimax/minimax-m2.7".limit = { context = 204800; output = 131072; };
    "moonshotai/kimi-k3".limit = { context = 1048576; output = 32768; };
    "x-ai/grok-4.20".limit = { context = 2000000; output = 131072; };
    "openai/gpt-5.2".limit = { context = 400000; output = 128000; };
    "anthropic/claude-sonnet-4.5".limit = { context = 200000; output = 64000; };
    "anthropic/claude-opus-4.8".limit = { context = 1000000; output = 128000; };
  };
in
{
  options.opencode = {
    enable = mkEnableOption "OpenCode with dotfiles policy and integrations";

    package = mkOption {
      type = types.package;
      default = pkgs.opencode;
      defaultText = lib.literalExpression "pkgs.opencode";
      description = "Underlying OpenCode package.";
    };

    globalAgentsFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Optional source for the user-global OpenCode AGENTS.md file.";
    };

    hookPlugins = mkOption {
      type = types.attrsOf types.path;
      default = { };
      description = "Hook plugin entry files to install and load; attr name becomes the plugin directory under opencode/plugins. Feature modules contribute entries so several modules can register hooks independently.";
    };

    shellPermissions = mkOption {
      type = types.listOf types.attrs;
      default = [ ];
      description = "OpenCode shell permission rules contributed by policy modules.";
    };

    denyPolicies = mkOption {
      type = types.listOf types.attrs;
      default = [ ];
      description = "OpenCode deny policies contributed by policy modules.";
    };

    globalSkills = {
      installedSource = mkOption {
        type = types.path;
        default = inputs.skills;
        defaultText = lib.literalExpression "inputs.skills";
        readOnly = true;
        description = "Pinned global skill source installed by Home Manager.";
      };
      sourceCheckout = mkOption {
        type = types.str;
        default = "/home/unseen/Documents/AI/skills";
        description = "Explicit editable checkout corresponding to the installed global skills.";
      };
    };

    commands = mkOption {
      type = types.attrsOf commandType;
      description = "Declarative user-global OpenCode commands.";
      default = defaultCommands // {
        skills.template = ''
          Load and follow the `skill-scope` skill for `/skills`.
          Command intent: List global, project-local, and relevant skills.
          User arguments (may be empty):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied. List project-local skills from the current repository's .opencode/skills and .agents/skills separately from global skills installed from ${cfg.globalSkills.installedSource}; the editable global checkout is ${cfg.globalSkills.sourceCheckout}. Apply any non-empty arguments as a filter.
        '';
        skills-new.template = ''
          Load and follow the `skill-scope` skill for `/skills-new`.
          Command intent: Create a reusable local or global skill.
          User arguments (may be empty):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied. Use project-local .opencode/skills or .agents/skills unless global scope is explicit; global source is ${cfg.globalSkills.sourceCheckout}. Never edit ${cfg.globalSkills.installedSource}.
        '';
        skill-edit.template = ''
          Load and follow the `skill-edit` and `skill-scope` skills for `/skill-edit`.
          Command intent: Improve an existing local or global skill.
          User arguments (may be empty):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied. Resolve local and global origins explicitly; edit global skills only in ${cfg.globalSkills.sourceCheckout}, never ${cfg.globalSkills.installedSource}.
        '';
        skill-skills-edit.template = ''
          Load and follow the `skill-edit` and `skill-scope` skills for `/skill-skills-edit` (alias of `/skill-edit`).
          Command intent: Alias for skill-edit.
          User arguments (may be empty):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied. Resolve local and global origins explicitly; edit global skills only in ${cfg.globalSkills.sourceCheckout}, never ${cfg.globalSkills.installedSource}.
        '';
        new-notify.template = ''
          Load and follow the `discord-reporting` skill for `/new-notify`.
          Command intent: Register a new named Discord webhook and its purpose.
          User arguments (name and purpose; the URL is read on stdin when not supplied):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied; ask for the webhook name, purpose, and URL as needed. Derive the hook name from the purpose, matching [a-z0-9][a-z0-9._-]*. Store the URL outside any repository with the discord-notify skill (init --to <name> --url -, mode 0600) and never echo or log the URL. Then record the channel and its routes in the global routing config at ''${XDG_CONFIG_HOME:-$HOME/.config}/discord-notify/routes.pl (channel/2, notify_route/2, notify_policy/1) and load-check it with swipl. Confirm registration with `discord-notify status` (masked ids only).
        '';
        notify.template = ''
          Load and follow the `discord-reporting` skill for `/notify`.
          Command intent: List notification locations and what belongs there, or update one.
          User arguments (may be empty; `<channel> update <new purpose>` edits that channel):
          $ARGUMENTS
          With no arguments: consult the global routing config at ''${XDG_CONFIG_HOME:-$HOME/.config}/discord-notify/routes.pl (channel/2, notify_route/2, notify_policy/1) and list every channel with its purpose and its routes; never print webhook URLs. With `<channel> update <purpose>`: update the channel/2 fact (and affected notify_route/2 facts) in routes.pl and load-check with swipl. Sending anything always requires asking the user first — notify_policy(ask_first) is binding.
        '';
        unfuck.template = ''
          Load and follow the `opencode-worker` and `opencode-orchestrate` skills for `/unfuck`.
          Command intent: Repair a path end-to-end with Astra Medium.
          User arguments (may be empty):
          $ARGUMENTS
          Do not invent a goal when no arguments were supplied. Resolve the logical model `astra-medium` through the shared resolver, then invoke the specialist only through `opencode-worker`; do not invent or hardcode a model ID. The parent retains repository orchestration.
        '';
      };
    };

    llmLog = {
      enable = mkEnableOption "routing OpenCode providers through llm-log";
      baseUrl = mkOption {
        type = types.str;
        default = "http://127.0.0.1:8787";
        description = "Base URL of the local llm-log proxy.";
      };
    };

    starintelLlm = {
      enable = mkEnableOption "StarIntel local inference models through llm-log";

      providerId = mkOption {
        type = types.str;
        default = "starintel-llm";
        description = "OpenCode provider id for the StarIntel local inference service.";
      };

      apiKeyFile = mkOption {
        type = types.str;
        default = "~/.config/llm-log/starintel-llm.key";
        description = "Private bearer-key file referenced through OpenCode's {file:} placeholder; never a Nix value.";
      };

      models = mkOption {
        type = types.attrsOf (
          types.submodule {
            options = {
              name = mkOption {
                type = types.str;
                description = "Display name shown in OpenCode model lists.";
              };
              context = mkOption {
                type = types.int;
                default = 4096;
                description = "Served context window.";
              };
              output = mkOption {
                type = types.int;
                default = 4096;
                description = "Per-request output token limit.";
              };
              attachment = mkOption {
                type = types.bool;
                default = false;
                description = "Whether the model accepts image attachments.";
              };
              toolCall = mkOption {
                type = types.bool;
                default = false;
                description = "Whether the model reliably emits OpenAI tool calls.";
              };
            };
          }
        );
        description = "StarIntel models published to OpenCode; each entry becomes <providerId>/<name>.";
        default = { };
      };
    };

    nanoGpt = {
      enable = mkEnableOption "NanoGPT (nano-gpt.com) hosted models in OpenCode";

      apiKeyFile = mkOption {
        type = types.str;
        default = "~/.config/nanogpt/api-key";
        description = "Private API-key file referenced through OpenCode's {file:} placeholder; never a Nix value. Shared with the pi agent's nanogpt provider.";
      };

      baseUrl = mkOption {
        type = types.str;
        default = "https://api.nano-gpt.com/api/v1";
        description = "NanoGPT OpenAI-compatible API endpoint (matches the pi agent's nanogpt provider).";
      };

      models = mkOption {
        description = "Curated NanoGPT model list seeded from the pi agent's nanogpt provider; each entry becomes a selectable nano-gpt/<id> reference.";
        default = nanogptProviderModels;
      };
    };

    web = {
      enable = mkEnableOption "persistent OpenCode web service and desktop launcher";

      hostname = mkOption {
        type = types.str;
        default = "127.0.0.1";
        description = "Hostname used by the managed OpenCode web service.";
      };

      port = mkOption {
        type = types.port;
        default = 4096;
        description = "TCP port used by the managed OpenCode web service.";
      };
    };
  };

  config = mkIf cfg.enable {
    assertions =
      map (name: {
        assertion = validCommandName name;
        message = "opencode.commands command name `${name}` is unsafe; use one flat alphanumeric name with only `.`, `_`, or `-` separators";
      }) (builtins.attrNames cfg.commands)
      ++ [
        {
          assertion = !cfg.starintelLlm.enable || cfg.llmLog.enable;
          message = "opencode.starintelLlm requires opencode.llmLog: the StarIntel provider routes through the llm-log capture plane";
        }
      ];

    xdg.configFile = commandFiles // hookPluginFiles;
    home.packages =
      lib.optional (opencodeWorker != null) opencodeWorker
      ++ lib.optionals cfg.web.enable [
        opencodeAttach
        opencodeWebOpen
      ]
      ++ [ opencodeGuardInit ];
    home.sessionVariables.OPENCODE_GLOBAL_SKILLS_CHECKOUT = cfg.globalSkills.sourceCheckout;

    home.file."${config.xdg.configHome}/opencode/AGENTS.md" = mkIf (cfg.globalAgentsFile != null) {
      source = cfg.globalAgentsFile;
    };

    # Legacy OpenCode config-root npm debris (V1-era plugin installs and a
    # superseded jsonc stub): each file is removed only when it is a regular
    # foreign file, never a symlink; node_modules only when it is a real
    # directory carrying an npm (.package-lock.json) or pnpm (.modules.yaml)
    # installation marker. Plugin dependencies now belong in the OpenCode
    # settings plugins list with npm version pins; anything else in the
    # config root is left for the operator.
    home.activation.opencodeLegacyDebris = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
      opencodeDir='${config.xdg.configHome}/opencode'
      for name in package.json bun.lock opencode.jsonc; do
        path="$opencodeDir/$name"
        if [ -e "$path" ] && [ ! -L "$path" ]; then
          $DRY_RUN_CMD rm -f -- "$path"
        fi
      done
      modules="$opencodeDir/node_modules"
      if [ -d "$modules" ] && [ ! -L "$modules" ] && { [ -f "$modules/.package-lock.json" ] || [ -f "$modules/.modules.yaml" ]; }; then
        $DRY_RUN_CMD rm -rf -- "$modules"
      fi
    '';

    # One-time migration: the global skills directory historically held real
    # copied directories instead of Home Manager symlinks. Remove only REAL
    # directories that the pinned skills input does not manage (symlinks and
    # anything the current generation installs are never touched), logging
    # each removal so the cleanup stays auditable.
    home.activation.opencodeSkillsDebris = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
      skillsDir='${config.xdg.configHome}/opencode/skills'
      if [ -d "$skillsDir" ]; then
        for entry in "$skillsDir"/*; do
          name="$(basename "$entry")"
          if [ -d "$entry" ] && [ ! -L "$entry" ]; then
            managed=0
            for managedName in ${lib.concatStringsSep " " inputs.skills.lib.skillNames}; do
              if [ "$name" = "$managedName" ]; then
                managed=1
                break
              fi
            done
            if [ "$managed" = 0 ]; then
              echo "opencodeSkillsDebris: removing unmanaged skill directory $entry"
              $DRY_RUN_CMD rm -rf -- "$entry"
            fi
          fi
        done
      fi
    '';

    xdg.desktopEntries.opencode-web = mkIf cfg.web.enable {
      name = "OpenCode Web";
      genericName = "AI Coding Workspace";
      comment = "Open the persistent local OpenCode web workspace";
      exec = "${opencodeWebOpen}/bin/opencode-web-open";
      icon = "applications-development";
      terminal = false;
      categories = [ "Development" ];
    };

    programs.opencode = {
      enable = true;
      package = cfg.package;
      enableMcpIntegration = true;
      settings = {
        permissions = cfg.shellPermissions;
        policies = cfg.denyPolicies;
        plugins = hookPluginPaths;
        provider = {
          openai.options.baseURL = mkIf cfg.llmLog.enable "${cfg.llmLog.baseUrl}/openai/v1";
          openrouter.options.baseURL = mkIf cfg.llmLog.enable "${cfg.llmLog.baseUrl}/openrouter/api/v1";
          anthropic.options.baseURL = mkIf cfg.llmLog.enable "${cfg.llmLog.baseUrl}/anthropic";
          ${cfg.starintelLlm.providerId} = mkIf cfg.starintelLlm.enable {
            npm = "@ai-sdk/openai-compatible";
            name = "StarIntel LLM (local)";
            options = {
              baseURL = "${cfg.llmLog.baseUrl}/starintel/v1";
              apiKey = "{file:${cfg.starintelLlm.apiKeyFile}}";
            };
            models = starintelProviderModels;
          };
          nano-gpt = mkIf cfg.nanoGpt.enable {
            npm = "@ai-sdk/openai-compatible";
            name = "NanoGPT";
            options = {
              baseURL = cfg.nanoGpt.baseUrl;
              apiKey = "{file:${cfg.nanoGpt.apiKeyFile}}";
            };
            models = cfg.nanoGpt.models;
          };
        };
        server = mkIf cfg.web.enable {
          hostname = cfg.web.hostname;
          port = cfg.web.port;
        };
      };
      web = mkIf cfg.web.enable {
        enable = true;
        extraArgs = [
          "--hostname"
          cfg.web.hostname
          "--port"
          (toString cfg.web.port)
        ];
      };
      themes.${outrun.name} = mkIf outrun.enable theme;
      cli = {
        diffs.wrap = "word";
        session = {
          sidebar = "auto";
          scrollbar = false;
          thinking = "hide";
        };
        animations = true;
        theme = mkIf outrun.enable { name = outrun.name; };
      };
    };
  };
}

%% doom_gptel_backends.pl -- gptel backend topology in .doom.d/config.org.
%% Verified 2026-12-14 during the gptel modernization (branch
%% feat/gptel-zai-coding-nanogpt, PR 380); evidence: scripts/check-literate-sync green, byte-compile green.

%% gptel tracks upstream master via (unpin! gptel) in packages.org.  As of
%% 0.9.9.6 (2026-09-06) the modern surface is: presets (gptel-make-preset,
%% gptel-preset command, @preset cookies, GPTEL_PRESET Org property),
%% gptel-system-prompt (gptel--system-message is an obsolete alias since
%% 0.9.9.6), steering, and gptel-org-set-topic (gptel-set-topic is an
%% obsolete alias since 0.7.5).
gptel_upstream('0.9.9.6', [presets, gptel_system_prompt, steering, mcp_integrations]).

%% z.ai GLM Coding Plan: gptel's recommended constructor is
%% gptel-make-deepseek (DeepSeek protocol dialect; adds structured JSON
%% output + reasoning handling).  The coding endpoint is required to spend
%% plan quota; the general /api/paas/v4 endpoint bills pay-as-you-go.
zai_coding_endpoint('https://api.z.ai/api/coding/paas/v4').
zai_coding_models([glm_5_4, glm_5_3, glm_5_3_flash]).
%% 2026-10-16: z.ai key types are separate; coding-plan keys at the coding
%% endpoint consume plan quota regardless of where else they work.
zai_key_types_separated(2026_10_16).

%% NanoGPT aggregator: OpenAI-compatible, Bearer auth.
nanogpt_endpoint('https://api.nano-gpt.com/api/v1/chat/completions').
nanogpt_models_in_use(['z-ai/glm-5.3', 'minimax/minimax-m2.7', 'openai/gpt-6.1-sol']).

%% authinfo identity split for api.z.ai: TWO entries exist in
%% ~/.authinfo.gpg.  `login opencode` belongs to OpenCode's own
%% zai-coding-plan provider and must not be consulted by gptel; the gptel
%% backend therefore searches :user "apikey".  Host-only auth-source search
%% over two secrets is ambiguous (car picks file order).
authinfo_identity(api_z_ai, opencode, 'OpenCode provider; do not reuse for gptel').
authinfo_identity(api_z_ai, apikey, 'gptel z.ai backend; dummy until operator pastes real key').
authinfo_identity(api_nano_gpt_com, apikey, 'gptel NanoGPT backend; dummy until operator pastes real key').

%% Verification recipe for .doom.d/config.el: byte-compile with Doom's
%% lisp dirs + every straight repo on load-path (macros use-package!,
%% map!, setq!, after! live in doom lisp/doom-lib.el / doom-packages.el).
%% Filter warnings to (syntax lexical); undefined-function warnings are
%% noise, syntax errors are failures.
config_el_bytecompile_check(
    'emacs -Q --batch: load-path += ~/.config/emacs/lisp, lisp/lib, all straight repos; byte-compile-file .doom.d/config.el').

%% Manual tangle gotcha: emacs -Q has no org-babel loaded;
%% (require 'org) (require 'ob-tangle) before org-babel-tangle-file.
%% config.org tangles 111 blocks (config.el + lisp/stringy-xml-auto-gen.el).
manual_tangle_gotcha('emacs -Q needs (require (quote org)) (require (quote ob-tangle))').

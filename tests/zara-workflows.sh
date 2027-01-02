#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
config="$repo_root/.config/zarathushtra/config.pl"
workflow_module="$repo_root/nix/home-manager/mods/zara-workflows.nix"
default_module="$repo_root/nix/home-manager/mods/default.nix"
desktop="$repo_root/nix/home-manager/systems/desktop/home.nix"
nixos_networking="$repo_root/nix/nixos/systems/flake/networking.nix"
updater="$repo_root/nix/home-manager/files/zarathushtra/bin/zara-system-update"
lyria_plugin="$repo_root/nix/home-manager/files/zarathushtra/plugins/lyria.py"

fail() {
  printf 'zara-workflows: %s\n' "$*" >&2
  exit 1
}

[[ -f "$config" ]] || fail "missing Home Manager-owned Zara base config"
[[ -f "$workflow_module" ]] || fail "missing Zara workflow Home Manager module"
[[ -f "$updater" ]] || fail "missing structured Zara system-update helper"
[[ -f "$lyria_plugin" ]] || fail "missing private OpenRouter Lyria plugin"

grep -Fq './zara-workflows.nix' "$default_module" || fail "workflow module is not imported"
grep -Fq 'inputs.qwen3-tts.homeManagerModules.default' "$default_module" || fail "Qwen3-TTS Home Manager module is not imported"
grep -Fq 'workflows.enable = true;' "$desktop" || fail "desktop profile does not enable Zara workflows"
grep -Fq 'services.qwen3-tts = {' "$desktop" || fail "desktop profile does not configure Qwen3-TTS"
qwen3_block="$(awk '/services\.qwen3-tts = \{/ {f=1} f {print} f && /};/ {exit}' "$desktop")"
grep -Fq 'enable = false;' <<<"$qwen3_block" || fail "desktop profile must keep the Qwen3-TTS service disabled"
grep -Fq 'autoStart = false;' <<<"$qwen3_block" || fail "desktop profile must not auto-start Qwen3-TTS"
grep -Fq 'backend = "cpu";' <<<"$qwen3_block" || fail "Qwen3-TTS must keep the validated CPU backend for its re-enable path"
! grep -Fq 'rocm' "$desktop" || fail "desktop profile must not reference the retired ROCm backend"
! grep -Fq '"qwen3-tts.service"' "$desktop" || fail "Zara must not pull Qwen3-TTS into the login transaction"
grep -Fq 'nixManaged = false;' "$desktop" || fail "desktop profile must keep mutable Zara config outside Home Manager"
grep -Fq 'enableAll = true;' "$desktop" || fail "desktop profile must install the complete pinned Zara plugin registry"
! grep -Fq 'registry = [ "zara-discord" "zara-persona" ];' "$desktop" || fail "desktop profile must not regress to a hand-picked Zara plugin subset"
grep -Fq 'cfg.plugins.enableAll' "$repo_root/nix/home-manager/mods/zara.nix" || fail "Zara Home Manager module does not implement full-registry selection"
grep -Fq 'allRegistryPluginNames' "$repo_root/nix/home-manager/mods/zara.nix" || fail "Zara Home Manager module does not derive all plugins from the pinned registry"
grep -Fq '"lyria.py" = ../../files/zarathushtra/plugins/lyria.py;' "$desktop" || fail "desktop profile does not install the private Lyria plugin"
grep -Fq 'OPENROUTER_API_KEY' "$lyria_plugin" || fail "Lyria plugin does not use the shared OpenRouter credential"
! grep -Eq 'OPENROUTER_API_KEY *= *["'\''"][^"'\'']+["'\'']' "$lyria_plugin" || fail "Lyria plugin must not embed an OpenRouter credential"
grep -Fq '".config/zarathushtra/config.pl"' "$workflow_module" || fail "workflow module does not own base config.pl"
! grep -Fq '".config/zarathushtra/config.local.pl"' "$workflow_module" || fail "Home Manager must not own mutable config.local.pl"

grep -Fq 'github:lost-rob0t/Qwen3-TTS_server' "$repo_root/flake.nix" || fail "Qwen3-TTS flake input is missing"
grep -Fq '"qwen3-tts": "qwen3-tts"' "$repo_root/flake.lock" || fail "Qwen3-TTS flake input is not locked"

! grep -Fq -- '--endpoint tcp://' "$desktop" || fail "local Zara must use its owner-private IPC default"
! grep -Fq -- '--security-dir' "$desktop" || fail "local Zara must not require CURVE setup"
! grep -Fq -- '--security-init' "$desktop" || fail "local Zara must not require security enrollment"
! grep -Fq '7731 # Zara authenticated ZARA/1 listener' "$nixos_networking" || fail "Arch Zara listener must not be modeled as NixOS firewall state"

grep -Fq 'search_engine("https://search.brave.com/search?q=~w").' "$config" || fail "Brave Search is not configured"
grep -Fq 'app_mapping(browser, ["brave"]).' "$config" || fail "normal Brave browser workflow missing"
grep -Fq 'app_mapping(scratch,' "$config" || fail "Emacs scratch workflow missing"
grep -Fq 'org-roam-dailies-goto-today' "$config" || fail "org-roam daily workflow missing"
grep -Fq 'zara-dictate' "$config" || fail "org-roam daily does not enter Zara dictation"
grep -Fq 'app_mapping(thunderbird, ["thunderbird"]).' "$config" || fail "Thunderbird workflow missing"
grep -Fq 'app_mapping(tor, ["torbrowser-launcher"]).' "$config" || fail "Tor Browser workflow missing"
grep -Fq 'app_mapping(feishin, ["feishin"]).' "$config" || fail "Feishin workflow missing"
grep -Fq 'https://music.youtube.com/' "$config" || fail "YouTube Music workflow missing"

for alias in "app_mapping('4chan'," "app_mapping('4'," 'app_mapping(fourchan,' 'app_mapping(four,' 'app_mapping(chan,' 'app_mapping(pol,' 'app_mapping(politically,' 'app_mapping(politically_incorrect,'; do
  grep -Fq "$alias" "$config" || fail "missing 4chan /pol/ alias: $alias"
done
[[ "$(grep -Fc 'https://boards.4chan.org/pol/' "$config")" -ge 8 ]] || fail "4chan variants do not all target /pol/"

grep -Fq 'verb_intent(latest, open, 1).' "$config" || fail "latest-PR compatibility phrase missing"
grep -Fq 'app_mapping(prs,' "$config" || fail "latest-PR compatibility mapping missing"
grep -Fq 'verb_intent(magit, open, 1).' "$config" || fail "Magit project workflow missing"
grep -Fq 'app_mapping(dotfiles,' "$config" || fail "dotfiles Magit alias missing"
grep -Fq '(magit-status (expand-file-name \"~/.dotfiles\"))' "$config" || fail "dotfiles Magit alias must target the live checkout"
grep -Fq '(dired (expand-file-name \"~/starintel\"))' "$config" || fail "StarIntel workspace open intent missing"
grep -Fq '(magit-status (expand-file-name \"~/starintel/starintel-server\"))' "$config" || fail "StarIntel server Magit alias missing"
grep -Fq '(magit-status (expand-file-name \"~/starintel/starintel-doc\"))' "$config" || fail "StarIntel doc Magit alias missing"
grep -Fq '(magit-status (expand-file-name \"~/starintel/star-lang\"))' "$config" || fail "StarIntel star-lang Magit alias missing"
grep -Fq '(magit-status (expand-file-name \"~/starintel/consortium\"))' "$config" || fail "StarIntel consortium Magit alias missing"
grep -Fq '(magit-status (expand-file-name \"~/starintel/quasar\"))' "$config" || fail "quasar Magit alias must target the StarIntel workspace"
grep -Fq '(magit-status (expand-file-name \"~/Documents/Projects/Zarathushtra\"))' "$config" || fail "zara Magit alias must target the live Zarathushtra checkout"
! grep -Fq 'symbolic-memory' "$config" || fail "symbolic-memory alias references a removed checkout"
grep -Fq 'verb_intent(update, open, 1).' "$config" || fail "update-system phrase mapping missing"
grep -Fq 'app_mapping(system, ["zara-system-update"]).' "$config" || fail "update-system helper mapping missing"

grep -Fq 'pkexec /usr/bin/pacman -Syu' "$updater" || fail "system update does not cross polkit boundary"
grep -Fq 'git -C "$DOTFILES" pull --ff-only' "$updater" || fail "system update dotfiles pull is not fast-forward-only"
grep -Fq 'home-manager switch --flake' "$updater" || fail "system update does not apply Home Manager"
! grep -Eqi '(sudo -S|NOPASSWD|password=|echo .+\| *sudo)' "$updater" || fail "system update contains forbidden password/sudo bypass"

adb_deploy="$repo_root/nix/home-manager/files/zarathushtra/bin/zara-adb-deploy"
[[ -f "$adb_deploy" ]] || fail "missing Forgejo-master Android auto-deploy script"
grep -Fq 'git.starintel.actor' "$adb_deploy" || fail "deploy script must fetch from the Forgejo instance"
! grep -Fq 'github.com' "$adb_deploy" || fail "deploy script must never touch the GitHub mirror"
grep -Fq 'install -r' "$adb_deploy" || fail "deploy script must preserve phone data on reinstall"
grep -Fq 'pm path' "$adb_deploy" || fail "deploy script must verify the installed package"
grep -Fq 'ZARA_ANDROID_DEBUG_KEYSTORE' "$adb_deploy" || fail "deploy script must sign with the update-compatible keystore"
grep -Fq 'systemd.user.services.zara-adb-deploy' "$workflow_module" || fail "workflow module does not wire the deploy service"
grep -Fq 'systemd.user.timers.zara-adb-deploy' "$workflow_module" || fail "workflow module does not wire the deploy timer"
grep -Fq 'TimeoutStartSec' "$workflow_module" || fail "deploy service must raise the oneshot timeout for cold builds"
grep -Fq 'adbDeploy.enable = true;' "$desktop" || fail "desktop profile does not enable Forgejo-master auto-deploy"

grep -Fq 'zaraExpert = (import ../../../.zara/experts { inherit pkgs; }).cli;' "$repo_root/nix/home-manager/mods/base.nix" || fail "base module does not install the zara-expert CLI"
grep -Fq 'zara-expert = zaraExperts.cli;' "$repo_root/flake.nix" || fail "flake zara-expert package missing"
grep -Fq 'zara-expert-cli = zaraExperts.cliCheck;' "$repo_root/flake.nix" || fail "flake zara-expert-cli check missing"
bash "$repo_root/.zara/experts/tests/cli-tests.sh" || fail "zara-expert CLI contract failed"

printf 'zara-workflows: ok\n'

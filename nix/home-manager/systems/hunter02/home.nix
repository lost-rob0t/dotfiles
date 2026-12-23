{ ... }:
{
  imports = [ ../desktop/home.nix ];

  # hunter02 is a full workstation: inherit the current desktop/LLM/MCP/Zara
  # stack and layer the host-specific security tooling on top.
  pentesting = {
    enable = true;
    cracking.enable = false;
    # Red-team anonymity: system Tor/I2P/torsocks/proxychains plus the
    # rotating Tor HTTP proxy (127.0.0.1:3128, HAProxy stats :4444).
    # Faster rotation: full circuit rebuild every 600s (upstream
    # minimum); per-instance circuits still rotate ~30s. No exit-country
    # pin by default (set pentesting.anonymity.torExitCountry to pin).
    anonymity = {
      enable = true;
      torInstances = 10;
      torRebuildInterval = 600;
      torExitCountry = null;
    };
  };

  homeManagerUpdater = {
    enable = true;
    hostName = "hunter02";
  };

  # hunter02 is used as a standalone Home Manager host, so Nix GUI programs
  # need access to the host graphics driver tree just like the flake profile.
  nixGl.enable = true;
}

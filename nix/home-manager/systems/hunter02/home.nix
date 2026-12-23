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
      # VM egress blocks/times-out direct Tor relay connections
      # (stuck at 5%): bootstrap via obfs4 bridges instead.
      bridges = {
        enable = true;
        lines = [
          "obfs4 185.117.73.71:31337 E315A7F8A5E2C1B4819D09D79C5A627D65C182AB cert=6A8hJlnBlk8wNW7PolPyT+i2RBsVLSrE8OS5ikV2d7tyHq0e3bO6coI6kAjRkJNtzZAmJA iat-mode=0"
          "obfs4 188.40.170.101:37342 D7ECB30D598214B98265FCFA7B68DFF22155883F cert=f/4Wt4jqq63DyXDiwXOJbhhUV872kEAdkWtaa6tNAx6yEgs4blFLF2rlz16yWYlXRDsyXA iat-mode=0"
        ];
      };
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

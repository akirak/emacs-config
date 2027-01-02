# SPDX-License-Identifier: MIT
{
  inputs = {
    flake-pins.url = "github:akirak/flake-pins";

    denix = {
      url = "github:yunfachi/denix";
      inputs.nixpkgs.follows = "flake-pins/unstable";
      inputs.home-manager.follows = "flake-pins/home-manager-unstable";
      # inputs.nix-darwin.follows = "flake-pins/nix-darwin";
    };

    # Extra packages used in the home-manager configuration
    xremap.url = "github:xremap/nix-flake";
    llm-agents.url = "github:numtide/llm-agents.nix";

    playwright-cli = {
      url = "github:akirak/nix-playwright-cli";
      inputs.nixpkgs.follows = "flake-pins/unstable";
    };

    tix = {
      url = "github:JRMurr/tix";
      # The upstream follows the nixos-unstable channel.
      # It must be nixpkgs-unstable (flake-pins/nixpkgs in this flake).
      inputs.nixpkgs.follows = "flake-pins/unstable";
    };

    riqi.url = "github:akirak/riqi";

    nix-sterling = {
      url = "github:akirak/nix-sterling";
      inputs.nixpkgs.follows = "flake-pins/unstable";
    };

    iets.url = "github:numtide/iets";
    ael.url = "github:akirak/ael-nix-flake";

    repotics.url = "github:akirak/repotics";

    # dux-shell
    dank-niri-windows = {
      url = "github:rochacbruno/DankNiriWindows";
      flake = false;
    };

    # Agent skills and extensions
    pstack-claude = {
      url = "github:michael-denyer/pstack-claude";
      flake = false;
    };
    mattpocock-skills = {
      url = "github:mattpocock/skills";
      flake = false;
    };
    security-audit-skill = {
      url = "github:cloudflare/security-audit-skill";
      flake = false;
    };
    unslop = {
      url = "github:heydamir/unslop";
      flake = false;
    };
    visual-explainer = {
      url = "github:nicobailon/visual-explainer";
      flake = false;
    };

    # Don't override the nixpkgs input so I can utilize the binary cache.
    zen-browser.url = "github:0xc000022070/zen-browser-flake";
  };

  outputs = _: { };
}

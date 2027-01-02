# Assisted-by: pi:deepseek-v4.1-flash
{
  paths,
  overlay,
}:
{ inputs, ... }:
let
  inherit (inputs) denix;

  extraOverlay =
    _final: prev:
    let
      inherit (prev.stdenv.hostPlatform) system;

      llm-agents-packages = inputs.llm-agents.packages.${prev.stdenv.system};
    in
    {
      inherit (inputs.flake-pins.packages.${system})
        spock-lang
        ;

      nix-index = inputs.nix-index-database.packages.${system}.nix-index-with-db;
      zen-browser = inputs.zen-browser.packages.${system}.default;
      tix = inputs.tix.packages.${system}.default;
      iets = inputs.iets.packages.${system}.default;
      repotics = inputs.repotics.packages.${system}.default;
      playwright-cli = inputs.playwright-cli.packages.${system}.default;

      inherit (inputs.nix-sterling.packages.${system})
        forge
        sterling-alloy
        sterling-forge
        ;

      inherit (inputs.ael.packages.${system})
        ael
        ael-skills
        ;

      dux-plugins = {
        niri-windows = inputs.dank-niri-windows;
      };

      agent-plugins = {
        mattpocock-skills = inputs.mattpocock-skills.outPath;
        pstack-claude = inputs.pstack-claude.outPath;
        security-audit-skill = inputs.security-audit-skill.outPath;
        unslop = inputs.unslop.outPath;
        visual-explainer = inputs.visual-explainer.outPath;
      };

      # Don't override the packages if the packages are provided from the parent scope
      dsh = prev.dsh or llm-agents-packages.dsh; # DeepSeek Shell
      omp = prev.omp or llm-agents-packages.omp; # Oh My Pi
      orca-ade = llm-agents-packages.orca; # Orca ADE (different package from orca in nixpkgs)
      claude-agent-acp = prev.claude-agent-acp or llm-agents-packages.claude-agent-acp;
    };

  overlays = [
    overlay
    extraOverlay
  ];

  mkConfigurations =
    moduleSystem:
    denix.lib.configurations {
      inherit moduleSystem paths;

      homeManagerUser = "akirakomamura";

      extensions = with denix.lib.extensions; [
        args
        (base.withConfig (
          _final: _prev: {
            args.enable = true;

            # Based on https://github.com/yunfachi/nix-config/blob/9ba35d6fc96a4eb86db72c91a0fc74e636c71f82/flake.nix#L25
            hosts.features = {
              enable = true;
              generateIsFeatured = true;
              features = [
                "cli"
                "gui"
                "coding"
              ];
              defaultByHostType = {
                desktop = [
                  "cli"
                  "gui"
                  "coding"
                ];
                server = [ ];
              };
            };
          }
        ))
      ];
      specialArgs = {
        inherit
          moduleSystem
          inputs
          overlays
          ;
      };
    };
in
{
  flake = {
    homeConfigurations = mkConfigurations "home";

    overlays.extras = extraOverlay;
  };
}

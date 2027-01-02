{
  delib,
  pkgs,
  lib,
  host,
  ...
}:
delib.module {
  name = "oh-my-pi";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      # currently only available from llm-agents.nix
      package = packageOption (
        # In case nixpkgs adds a different package.
        assert (pkgs.omp.meta.homepage == "https://omp.sh");
        pkgs.omp
      );

      settings = {
        models = {
          providers = attrsOfOption (submodule {
            options = {
              baseUrl = noNullDefault (strOption null);
              authHeader = boolOption false;
            };
          }) { };
        };

        config = attrsOption { };

        mcp = attrsOption { };
      };

      mcpServers = {
        linear = {
          enable = boolOption false;
          url = strOption "https://mcp.linear.app/mcp";
        };
      };

      extensions = attrsOfOption (submodule {
        options = {
          source = noNullDefault (pathOption null);
        };
      }) { };
    };

  home.ifEnabled =
    { cfg, ... }:
    let
      inherit (pkgs.writers) writeYAML writeJSON;

      hasModelConfig = cfg.settings.models.providers != { };

      hasConfig = cfg.settings.config != { };

      presetMcpServers = {
        linear = {
          enable = cfg.mcpServers.linear.enable;
          config = {
            type = "http";
            url = cfg.mcpServers.linear.url;
          };
        };
      };

      enabledMcpServers = lib.mapAttrs (_: preset: preset.config) (
        lib.filterAttrs (_: preset: preset.enable) presetMcpServers
      );

      rawMcp = cfg.settings.mcp;

      mcpServers = enabledMcpServers // (rawMcp.mcpServers or { });

      mcpConfig = if mcpServers == { } then rawMcp else rawMcp // { inherit mcpServers; };

      hasMcpConfig = mcpConfig != { };
    in
    {
      home.packages = [
        cfg.package
      ];

      home.file = {
        ".omp/agent/models.yml" = lib.mkIf hasModelConfig {
          source = writeYAML "models.yml" {
            providers = cfg.settings.models.providers;
          };
        };
        ".omp/agent/config.yml" = lib.mkIf hasConfig {
          source = writeYAML "config.yml" cfg.settings.config;
        };
        ".omp/agent/mcp.json" = lib.mkIf hasMcpConfig {
          source = writeJSON "mcp.json" mcpConfig;
        };
      }
      // lib.mapAttrs' (
        name: extension:
        lib.nameValuePair ".omp/agent/extensions/${name}" {
          inherit (extension) source;
        }
      ) cfg.extensions;
    };
}

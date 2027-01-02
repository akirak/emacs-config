# SPDX-License-Identifier: MIT
{
  delib,
  pkgs,
  host,
  ...
}:
let
  manifest = pkgs.writeText "plugin.json" (
    builtins.toJSON {
      name = "spock-lang";
      description = "Agent skills for the Spock language";
    }
  );

  plugin = pkgs.runCommand "spock-lang-plugin" { } ''
    mkdir -p "$out/.claude-plugin" "$out/skills"
    cp ${manifest} "$out/.claude-plugin/plugin.json"
    cp -r --no-preserve=mode ${pkgs.spock-lang.skills}/skills/* "$out/skills/"
  '';
in
delib.module {
  name = "agent-plugins.spock-lang";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption "${plugin}";
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      spock-lang.enable = true;

      agent-plugins.sources.spock-lang = {
        path = cfg.src;
        default = false;
      };
    };
}

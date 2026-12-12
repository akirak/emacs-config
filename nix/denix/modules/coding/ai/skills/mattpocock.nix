{
  delib,
  pkgs,
  lib,
  host,
  ...
}:
delib.module {
  name = "agent-skills.mattpocock";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.mattpocock-skills;

      # The upstream repository groups the skills by category, so each category
      # becomes a separate source. `in-progress` is disabled by default, because
      # the upstream describes it as work in progress.
      categories = attrsOfOption bool {
        engineering = true;
        in-progress = false;
        misc = true;
        productivity = true;
      };

      # A lower priority than the personal skills, so that a skill of the same
      # name in the personal skills takes precedence.
      priority = intOption 2;
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    let
      enabledCategories = lib.filterAttrs (_category: enabled: enabled) cfg.categories;
    in
    {
      agent-skills.sources = lib.mapAttrs' (
        category: _enabled:
        lib.nameValuePair "mattpocock-${category}" {
          path = cfg.src + "/skills/${category}";
          inherit (cfg) priority;
        }
      ) enabledCategories;
    };
}

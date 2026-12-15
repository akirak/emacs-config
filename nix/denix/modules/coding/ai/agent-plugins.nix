{
  delib,
  host,
  lib,
  ...
}:
delib.module {
  name = "agent-plugins";

  options =
    with delib;
    moduleOptions (args: {
      enable = boolOption host.codingFeatured;

      # Codex and Pi don't support Claude-style plugins directly.
      roots = listOfOption str (
        lib.optional args.myconfig.claude-code.enable ".claude/plugins"
        ++ lib.optional args.myconfig.devin-cli.enable ".devin/plugins"
        ++ lib.optional args.myconfig.oh-my-pi.enable ".omp/agent/plugins"
      );

      sources = attrsOfOption (submodule {
        options = {
          path = noNullDefault (pathOption null);
          default = boolOption true;
        };
      }) { };
    });

  home.ifEnabled =
    { cfg, ... }:
    let
      pluginName =
        sourceName: path:
        let
          manifestPath = path + "/.claude-plugin/plugin.json";
        in
        if builtins.pathExists manifestPath then
          let
            manifest = builtins.fromJSON (builtins.readFile manifestPath);
          in
          manifest.name or sourceName
        else
          sourceName;

      plugins = lib.mapAttrsToList (
        sourceName: source:
        let
          name = pluginName sourceName source.path;
        in
        {
          inherit name;
          inherit (source) path default;
        }
      ) cfg.sources;

      mkPluginFiles =
        root: selected:
        map (plugin: lib.nameValuePair "${root}/${plugin.name}" { source = plugin.path; }) selected;

      # The shared directory contains every configured plugin, including
      # non-default ones. Roots receive only the plugins marked as default.
      sharedPlugins = mkPluginFiles ".config/agents/plugins" plugins;

      rootPlugins = lib.concatMap (
        root: mkPluginFiles root (lib.filter (plugin: plugin.default) plugins)
      ) cfg.roots;
    in
    {
      home.file = lib.listToAttrs (sharedPlugins ++ rootPlugins);
    };
}

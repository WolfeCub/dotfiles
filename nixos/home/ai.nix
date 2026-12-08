_: {
  flake.homeModules.ai = {
    lib,
    pkgs,
    dfRoot,
    ...
  }: {
    home.packages = with pkgs; [
      unstable.claude-code
      unstable.opencode
      unstable.pi-coding-agent
      unstable.tuicr
    ];

    home.file.".claude/themes".source = dfRoot + /claude/.claude/themes;

    home.mergeJson.".claude/settings.json" = lib.importJSON (dfRoot + /claude/.claude/settings.json);

    home.mergeJson.".pi/agent/settings.json" = lib.importJSON (dfRoot + /pi/.pi/agent/settings.json);
    home.file.".pi/agent/extensions/llama-swap.ts".source = dfRoot + /pi/.pi/agent/extensions/llama-swap.ts;
    # Last matching rule wins; mergeJson would sort the rules alphabetically.
    home.file.".pi/agent/extensions/pi-permission-system/config.json".source = dfRoot + /pi/.pi/agent/extensions/pi-permission-system/config.json;
  };
}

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
      # pi shells out to npm to install `packages` from settings.json.
      (symlinkJoin {
        name = "pi-coding-agent";
        paths = [unstable.pi-coding-agent];
        nativeBuildInputs = [makeWrapper];
        postBuild = "wrapProgram $out/bin/pi --prefix PATH : ${lib.makeBinPath [nodejs]}";
      })
      unstable.tuicr
    ];

    home.file.".claude/themes".source = dfRoot + /claude/.claude/themes;

    home.mergeJson.".claude/settings.json" = lib.importJSON (dfRoot + /claude/.claude/settings.json);

    home.mergeJson.".pi/agent/settings.json" = lib.importJSON (dfRoot + /pi/.pi/agent/settings.json);
    home.file.".pi/agent/extensions/llama-swap.ts".source = dfRoot + /pi/.pi/agent/extensions/llama-swap.ts;
    home.file.".pi/agent/extensions/pi-automode-classifier/config.json".source = dfRoot + /pi/.pi/agent/extensions/pi-automode-classifier/config.json;
  };
}

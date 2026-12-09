_: {
  flake.homeModules.ai = {
    config,
    lib,
    pkgs,
    dfRoot,
    ...
  }: let
    cfg = config.llmfiles;
    llm = config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/llmfiles/${cfg.profile}";
  in {
    options.llmfiles.profile = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "Subfolder of ~/llmfiles to link CLAUDE.md and skills from.";
    };

    config = lib.mkMerge [
      {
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
      }

      (lib.mkIf (cfg.profile != null) {
        home.file.".claude/CLAUDE.md".source = "${llm}/CLAUDE.md";
        home.file.".agents/skills".source = "${llm}/skills";

        # Per-skill links keep Claude's synced skills out of ~/.agents/skills.
        home.activation.linkAgentSkills = lib.hm.dag.entryAfter ["linkGeneration"] ''
          mkdir -p ~/.claude/skills
          for d in ~/.agents/skills/*/; do
            [ -d "$d" ] && ln -sfn "''${d%/}" ~/.claude/skills/
          done
        '';
      })
    ];
  };
}

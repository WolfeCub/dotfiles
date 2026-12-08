_: {
  flake.homeModules.merge-json = {
    config,
    lib,
    pkgs,
    ...
  }: let
    json = pkgs.formats.json {};
    files = lib.mapAttrs (path: value: json.generate (baseNameOf path) value) config.home.mergeJson;

    # Drop keys the previous generation set but this one doesn't, then overlay this one.
    merge = pkgs.writeText "merge-json.jq" ''
      def leaves: if type == "object" then to_entries[] | [.key] + (.value | leaves) else [] end;
      ($new | [leaves]) as $keep
      | delpaths([$old | leaves | select(IN($keep[]) | not)]) * $new
    '';
  in {
    options.home.mergeJson = lib.mkOption {
      type = lib.types.attrsOf json.type;
      default = {};
      description = "JSON files under $HOME that apps also write. Nix keys are deep-merged over the file on activation.";
    };

    config.home.extraBuilderCommands = lib.concatStrings (lib.mapAttrsToList (path: file: ''
        mkdir -p "$out/merge-json/${dirOf path}"
        ln -s ${file} "$out/merge-json/${path}"
      '')
      files);

    config.home.activation.mergeJson = lib.hm.dag.entryAfter ["writeBoundary"] (
      lib.concatStrings (lib.mapAttrsToList (path: file: ''
          f="$HOME/${path}"
          old="''${oldGenPath-}/merge-json/${path}"
          [ -e "$old" ] || old=${json.generate "empty.json" {}}
          mkdir -p "$(dirname "$f")"
          [ -s "$f" ] || echo '{}' > "$f"
          ${lib.getExe pkgs.jq} --argjson old "$(cat "$old")" --argjson new "$(cat ${file})" -f ${merge} "$f" > "$f.tmp"
          mv "$f.tmp" "$f"
        '')
        files)
    );
  };
}

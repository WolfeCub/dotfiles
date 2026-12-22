{inputs, ...}: {
  flake.homeModules.darktower = {
    pkgs,
    dfRoot,
    ...
  }: {
    imports =
      [inputs.nixcord.homeModules.nixcord]
      ++ (with inputs.self.homeModules; [
        shell
        ai
        firefox
        neovim
        fonts
        mangoConfig
        umbrielConfig
        noctalia
        ghostty
        polkit
        rex
      ]);

    home.packages = let
      orca-slicer-wrapped = pkgs.symlinkJoin {
        name = "orca-slicer";
        paths = [pkgs.unstable.orca-slicer];
        buildInputs = [pkgs.makeWrapper];
        postBuild = ''
          wrapProgram $out/bin/orca-slicer \
            --suffix XDG_DATA_DIRS : "${pkgs.gtk3}/share/gsettings-schemas/${pkgs.gtk3.name}" \
            --set GDK_BACKEND x11 \
            --set WEBKIT_DISABLE_DMABUF_RENDERER 1
        '';
      };
    in
      with pkgs; [
        wl-clipboard
        chromium
        orca-slicer-wrapped
        inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.submersion
        inputs.rex-rune.packages.${pkgs.stdenv.hostPlatform.system}.default
        (writeShellScriptBin "vesktop-mute" ''
          dir="''${XDG_RUNTIME_DIR:?XDG_RUNTIME_DIR is not set}/vesktop-global-mute"
          mkdir -p -m 700 "$dir"
          touch "$dir/mute"
        '')
      ];

    programs.nixcord = {
      enable = true;
      discord.enable = false;
      vesktop.enable = true;

      # Sunbird pins its own Phoenix build (stable channel on x86-64)
      discord.phoenix = {
        enable = true;
        clientMod = "sunbird";
      };

      # Global mute toggle, triggered by vesktop-mute
      userPlugins.GlobalMute = dfRoot + /vesktop/globalMute;
      extraConfig.plugins.GlobalMute.enable = true;
    };
  };
}

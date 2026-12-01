_: {
  flake.nixosModules.audio = {pkgs, ...}: let
    dt770-autoeq = pkgs.fetchurl {
      name = "dt770-pro-autoeq.txt";
      url = "https://raw.githubusercontent.com/jaakkopasanen/AutoEq/853360a1626b387e1d3d87f3f7ad8c7514d30839/results/oratory1990/over-ear/Beyerdynamic%20DT%20770%20Pro/Beyerdynamic%20DT%20770%20Pro%20ParametricEQ.txt";
      hash = "sha256-ueFG91k4pDd8LCdXc7v8Cn9/K/J6wjPwmu5axgAkgE8=";
    };
  in {
    security.rtkit.enable = true;
    services.pipewire = {
      enable = true;
      alsa.enable = true;
      alsa.support32Bit = true;
      pulse.enable = true;

      extraConfig.pipewire."90-dt770-autoeq" = {
        "context.modules" = [
          {
            name = "libpipewire-module-filter-chain";
            args = {
              "node.description" = "DT 770 Pro (AutoEQ)";
              "media.name" = "DT 770 Pro (AutoEQ)";
              "filter.graph" = {
                nodes = [
                  {
                    type = "builtin";
                    name = "eq";
                    label = "param_eq";
                    config.filename = "${dt770-autoeq}";
                  }
                ];
                inputs = ["eq:In 1" "eq:In 2"];
                outputs = ["eq:Out 1" "eq:Out 2"];
              };
              "audio.channels" = 2;
              "audio.position" = ["FL" "FR"];
              "capture.props" = {
                "node.name" = "effect_input.dt770_autoeq";
                "media.class" = "Audio/Sink";
              };
              "playback.props" = {
                "node.name" = "effect_output.dt770_autoeq";
                "node.passive" = true;
                "target.object" = "alsa_output.usb-Generic_Blue_Microphones_2203BAH01418-00.analog-stereo";
              };
            };
          }
        ];
      };
    };

    hardware = {
      bluetooth.enable = true;
      alsa.enablePersistence = true;
    };

    environment.systemPackages = with pkgs; [
      alsa-utils
    ];
  };
}

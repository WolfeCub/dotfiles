_: {
  flake.homeModules.firefox = {pkgs, ...}: {
    home.packages = [
      (pkgs.firefox-devedition.override {
        # Lets mozilla.cfg use privileged APIs to register the stylesheet below.
        extraAutoConfig = ''
          pref("general.config.sandbox_enabled", false);
        '';
        # Nova is locked on by default; mozilla.cfg runs after the defaults, so
        # lockPref overrides it. With Nova off, the built-in themes' selected-tab
        # rule references --tab-border-color-accent, which only Nova defines, so
        # the whole background is invalid and the active tab renders transparent.
        # The user sheet restores the plain selected-tab background.
        # (This file goes through an unquoted bash heredoc: avoid $ and backticks.)
        extraPrefs = ''
          lockPref("browser.nova.enabled", false);
          try {
            var sss = Components.classes["@mozilla.org/content/style-sheet-service;1"]
              .getService(Components.interfaces.nsIStyleSheetService);
            var css = ".tab-background:is([selected]:not([multiselected])) {" +
              " background: var(--tab-background-color-selected) !important; }";
            var uri = Components.classes["@mozilla.org/network/io-service;1"]
              .getService(Components.interfaces.nsIIOService)
              .newURI("data:text/css," + encodeURIComponent(css));
            sss.loadAndRegisterSheet(uri, sss.USER_SHEET);
          } catch (e) {
            Components.utils.reportError(e);
          }
        '';
      })
    ];

    xdg.desktopEntries.firefox-private = {
      name = "Firefox Developer Edition (Private)";
      exec = "firefox-devedition --private-window %U";
      icon = "firefox-devedition";

      categories = ["Network" "WebBrowser"];
      genericName = "Web Browser";
      mimeType = [
        "text/html"
        "text/xml"
        "application/xhtml+xml"
        "application/vnd.mozilla.xul+xml"
        "x-scheme-handler/http"
        "x-scheme-handler/https"
      ];

      startupNotify = true;
      terminal = false;
      type = "Application";
    };
  };
}

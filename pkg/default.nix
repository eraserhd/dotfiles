{ ... }:

{
  config = {
    nixpkgs.overlays = [
      (final: prev: {
        local = (prev.local or {}) // {
          display-mode = prev.callPackage ./display-mode {};
          firefox-tabs = prev.callPackage ./firefox-tabs {};
          git-scripts = prev.callPackage ./git-scripts {};
          kak-scrollback-pager = prev.callPackage ./kak-scrollback-pager {};
          monitor-follows-mouse = prev.callPackage ./monitor-follows-mouse {};
          wake-watcher = prev.callPackage ./wake-watcher {};
        };
      })
    ];
  };
}

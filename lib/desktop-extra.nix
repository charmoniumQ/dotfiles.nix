{ config, pkgs, lib, ... }:
let ignoreVulnerabilities = pkg: pkg.overrideAttrs (super: {
      meta = super.meta // {
        knownVulnerabilities = [];
      };
    });
in {
  config = {
    home = lib.attrsets.optionalAttrs config.desktop.enable {
      packages = with pkgs; [
        # TODO: lshw-gui conflicts with lshw
        pdftk
        poppler-utils # Deepseek prefers to use poppler-utils
        gthumb
        distrobox
        yt-dlp
        android-tools

        friture

        #qbz

        # Matrix client battle
        (nheko.override (super: {
          olm = ignoreVulnerabilities super.olm;
          mtxclient = super.mtxclient.override (super: {
            olm = ignoreVulnerabilities super.olm;
          });
        }))
        # cinny-desktop # no threads
        # fluffychat
        #element-desktop # resource hog

        signal-desktop # needed to attach files, sometimes

        # Fixes Warning: qt.qpa.plugin: Could not find the Qt platform plugin "wayland" in ""
        qt5.qtwayland

        #kdePackages.discover # Optional: Install if you use Flatpak or fwupd firmware update sevice
        #kdePackages.kcalc # Calculator
        #kdePackages.ksystemlog # KDE SystemLog Application
        #kdiff3 # Compares and merges 2 or 3 files or directories
        #kdePackages.isoimagewriter # Optional: Program to write hybrid ISO files onto USB disks
        #kdePackages.partitionmanager # Optional Manage the disk devices, partitions and file systems on your computer
        #hardinfo2 # System information and benchmarks for Linux systems

        # Fonts
        cantarell-fonts
        dejavu_fonts
        eb-garamond
        fira
        fira-code
        fira-code-symbols
        ibm-plex
        inconsolata
        noto-fonts
        noto-fonts-color-emoji
        noto-fonts-monochrome-emoji
        roboto
        roboto-slab
        symbola
        ubuntu-sans
        ubuntu-sans-mono
        ubuntu-classic

        nerd-fonts.noto
        nerd-fonts.fira-code
        nerd-fonts.im-writing
        nerd-fonts.inconsolata
        nerd-fonts.roboto-mono
        #nerd-fonts.symbols
        nerd-fonts.ubuntu
        nerd-fonts.ubuntu-sans
        nerd-fonts.ubuntu-mono
      ];
    };
    fonts = {
      fontconfig = {
        enable = true;
        antialiasing = true;
      };
    };
  };
}

{ pkgs, ... }:

{
  config.home.packages =
    with pkgs;
    let
      cli =
        let
          coreutils = [
            bat
            bash
            bottom
            dust
            dutree
            curl
            efibootmgr
            eza
            fd
            fzf
            gnugrep
            gzip
            gnused
            gnutar
            gnupg
            htop
            hledger # plain-text accounting
            hledger-ui
            hledger-web
            inxi
            just
            less
            lsof
            lshw
            netcat-openbsd
            (lib.lowPrio ncurses) # its terminfo also ships ghostty, which conflicts with programs.ghostty
            openssl
            pandoc
            procs
            pv
            puredata
            plugdata
            rm-improved
            ripgrep
            socat
            traceroute
            tree
            tldr
            unzip
            wget
            which
            xz
            yq
            jq
            zoxide
            zip
          ];
        in
        coreutils
        ++ [
          aichat
          bibutils
          claude-code
          cpulimit
          cryptsetup # software encryption
          # dust
          devenv
          flatpak
          f2fs-tools
          gcc13
          gdb
          gh # github cli
          git-filter-repo
          bear
          cachix
          difftastic
          graphviz
          nixos-generators
          ollama-rocm
          jupyter
          usbutils
          uv # python pip
          nix-melt
          nix-tree
          nix-prefetch-git
          # nodejs # bundled with openclaw...
          # pnpm # bundled with openclaw...
          pciutils
          micro
          monero-cli
          refind
          rustup
          sedutil # applied patch in sed.nix
          vim
          virtualenv
          (
            let
              tex = pkgs.texlive.combine {
                inherit (pkgs.texlive) scheme-full luatex;
                # dvisvgm dvipng # for preview and export as html
                # wrapfig amsmath ulem hyperref capt-of;
              };
            in
            tex
          )
        ];
      audio = [
        a2jmidid # alsa to jack midi
        alsa-utils
        alsa-scarlett-gui # control focusrite scarlett audio interface
        amberol # music player
        bitwig-studio
        carla
        drumkv1 # drum machine
        ffmpeg
        glava # visualizer
        guitarix # guitar amp
        gxplugins-lv2 # guitarix lv2 plugins
        hydrogen # drum machine
        helvum # graph view
        jackmix # mixer
        jackmeter # graph view
        mixxx # dj
        neural-amp-modeler-lv2 # guitar amp
        patchage # graph view
        paulstretch # time stretcher
        pavucontrol
        reaper
        spotify-player
        # surge
        surge-xt # wavetable synth https://surge-synthesizer.github.io/
        qjackctl # graph view
        qpwgraph # graph view
        vmpk # virtual midi piano keyboard
        vkeybd # virtual midi piano keyboard
        vital # wavetable synth
        yabridge # vst bridge
        yabridgectl # vst bridge
      ];
      gui =
        let
          vm = [
            qemu
            gnome-boxes
            wineWow64Packages.stableFull
            (lutris.override {
              extraLibraries =
                pkgs: with pkgs; [
                  openssl
                  zenity
                ];
            })
            # q4wine # qt-based gui for wine
          ];
        in
        vm
        ++ [
          aliza # mri scans
          antigravity # google's agentic code editor
          claro # Claro desktop app, overwritten with env variables
          claro-notification-schedule # claro
          code-cursor # ai code editor
          claude-desktop
          firefox
          dconf-editor
          gnome-terminal # terminal emulator
          gimp
          gthumb
          gparted
          gnome-software
          kooha # screen recorder
          libreoffice-fresh
          # minecraft
          prismlauncher
          obs-studio # screen recorder
          onlyoffice-desktopeditors
          obsidian
          pomodoro
          pinta # paint
          spotify
          tor
          tor-browser
          # ungoogled-chromium
          vscode
          warp-terminal
          waveterm # terminal emulator
          weasis
          windsurf # ai code editor
          wireshark
          wpsoffice
        ];
      deps = [
        meslo-lgs-nf # font
        gmp # gnu multiple precision arithmetic library
        xclip
      ];
    in
    builtins.concatLists [
      cli
      audio
      gui
      deps
    ];
}

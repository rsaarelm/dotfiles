{ pkgs, ... }:

{
  environment = {
    systemPackages = with pkgs; [
      # System
      acpi
      acpitool
      at
      bluez
      #cachix
      coreutils
      exfat
      inotify-tools
      lm_sensors
      openssl
      pciutils
      pkg-config
      psmisc
      usbutils

      # Basic tools
      btop
      busybox
      caddy
      direnv
      entr
      envsubst
      eza
      fastfetch
      fd
      ffmpeg
      file
      fzf
      ghostscript
      git
      git-annex
      gnumake
      helix
      hledger
      imagemagick
      jq
      #jujutsu
      just
      links2
      llama-cpp
      lynx
      moreutils
      mosh
      ncdu
      neovim
      nix-index
      nixfmt
      optipng
      p7zip
      pandoc
      pinentry-tty
      pwgen
      ripgrep
      sshfs
      #texlive.combined.scheme-small
      tmux
      tokei
      tree-sitter
      unzip
      wget
      xsel
      xxd
      #yewtube
      yt-dlp
      zoxide

      # Programming language stuff
      # (Stuff not in active use commented out, these bring up the system install size...)

      # Agda
      #(agda.withPackages (p: [ p.standard-library ]))

      # C/++
      clang-tools
      gcc

      # Fennel
      #fennel-ls
      #fnlfmt

      # Haskell
      #stack

      # Idris
      #idris2
      #idris2Packages.idris2Lsp

      # JavaScript
      nodejs

      # Lua
      #lua-language-server
      #stylua

      # Markdown
      rumdl

      # Python
      #basedpyright
      (python3.withPackages (
        python-pkgs: with python-pkgs; [
          scipy
          pandas
        ]
      ))
      python3Packages.ipython
      ruff
      uv

      # Rust
      cargo
      cargo-outdated
      clippy
      rust-analyzer
      rust-script
      rustc
      rustfmt

    ];

    variables = {
      EDITOR = pkgs.lib.mkOverride 0 "nvim";
      TERMINAL = "alacritty";

      XCURSOR_THEME = "Adwaita";
    };
  };

  programs.gnupg.agent = {
    enable = true;
    pinentryPackage = pkgs.pinentry-tty;
  };
  services.pcscd.enable = true;

  services.displayManager = {
    defaultSession = "none+i3";

    autoLogin.enable = true;
    autoLogin.user = "rsaarelm";
  };

  services.xserver = {
    enable = true;

    displayManager.lightdm.enable = true;
    windowManager.i3 = {
      enable = true;
      extraPackages = with pkgs; [
        dunst
        i3lock
        i3status-rust
        libnotify
        pavucontrol
        rofi

        alacritty
        blender
        chromium
        gimp
        keepass
        maim
        mpv
        neovim-qt
        scrot
        sxiv
        xclip
        xrefresh
        zathura

        godot_4
        gdscript-formatter
      ];
    };

    xkb = {
      layout = "us";
      variant = "colemak";
      options = "ctrl:nocaps";
    };

    desktopManager.xterm.enable = false;

    # Lock screen automatically.
    xautolock = {
      enable = true;
      time = 60; # minutes
      locker = "${pkgs.i3lock}/bin/i3lock --color 1166ee";
      notify = 20; # seconds
      notifier = "${pkgs.libnotify}/bin/notify-send 'Locking machine in 20 seconds'";
      extraOptions = [ "-detectsleep" ];
    };
  };

  fonts.packages = with pkgs; [
    font-misc-misc
    terminus_font
    intel-one-mono
    nerd-fonts.envy-code-r
    source-code-pro

    # Fonts with extra symbols
    noto-fonts-cjk-sans
  ];

  # Hide immobile mouse cursor.
  services.unclutter-xfixes.enable = true;

  # PipeWire audio
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };
}

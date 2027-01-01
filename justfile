#TODO just vscode extensions

regenerate-dconf-nix:
    nix run nixpkgs#dconf2nix -- -i home-manager/gnome/dconf_settings.helper -o home-manager/gnome/dconf.nix

# https://nixos.org/manual/nixos/stable/#sec-changing-config
build:
    just regenerate-dconf-nix
    nixos-rebuild build --flake .#omen-w-hm

build-all:
    just regenerate-dconf-nix
    nixos-rebuild build --flake .#omen
    nixos-rebuild build --flake .#omen-w-hm
    nixos-rebuild build --flake .#barplus
    nixos-rebuild build --flake .#pendlive
    nix build .#homeConfigurations.zmrocze@omen.activationPackage

# full with hm
apply:
    just regenerate-dconf-nix
    bash apply.sh

# separate to home-manager
apply-system:
    bash apply-system.sh

# just hm
apply-home:
    just regenerate-dconf-nix
    bash apply-home.sh

# macOS (nemo); run on the mac
build-darwin:
    darwin-rebuild build --flake .#nemo

# also upgrades Homebrew casks, which can download hundreds of MB
apply-darwin:
    bash apply-darwin.sh

# same, but leaves already installed casks at their current version
apply-darwin-nocasks:
    bash apply-darwin.sh nemo-nocasks

# first-time setup on the mac, before darwin-rebuild exists.
# Needs nix (https://nixos.org/download) and Homebrew (https://brew.sh) installed first.
# Runs darwin-rebuild from the nix-darwin version locked in flake.lock.
bootstrap-darwin:
    sudo nix --extra-experimental-features 'nix-command flakes' run --inputs-from . nix-darwin#darwin-rebuild -- switch --flake .#nemo

# evaluate the darwin config without building (works from linux)
eval-darwin:
    nix eval --raw .#darwinConfigurations.nemo.system.drvPath

pendlive-iso:
    nixos-generate --format iso --flake .#pendlive -o pendlive-iso

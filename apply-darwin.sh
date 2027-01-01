#!/bin/sh
# first time (darwin-rebuild not installed yet):
# sudo nix --extra-experimental-features 'nix-command flakes' run nix-darwin/master#darwin-rebuild -- switch --flake ~/dotfiles#nemo
cd ~/dotfiles || exit
sudo darwin-rebuild switch --flake ".#${1:-nemo}"

#!/bin/bash
sudo nixos-rebuild switch --option extra-substituters https://install.determinate.systems --option extra-trusted-public-keys cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= --flake .#zephyrus --upgrade

git remote add origin git@github.com:aahsnr-configs/nix-desktop-apps.git

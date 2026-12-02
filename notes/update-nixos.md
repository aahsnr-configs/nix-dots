# Update NixOS

- Update all flake inputs (including CachyOS kernel):  
  `nix flake update`

- Then rebuild/switch as usual:
  `sudo nixos-rebuild switch --flake .#<host>`

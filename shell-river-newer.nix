# A development shell for a river new enough to speak river_touch_gestures_v1
# (#177).  The ordinary `shell.nix' pins flake.lock, where river is 0.4.6 and
# has no touch-gesture global; this shell takes the ambient <nixpkgs> instead,
# and refuses to start if that river is still below 0.5.0.
#
#   nix-shell shell-river-newer.nix
#   nix-shell shell-river-newer.nix --run 'make build integration REQUIRE_INTEGRATION=1'
#
# Point NIX_PATH at a nixpkgs carrying river >= 0.5.0 when the ambient one
# is older (this tarball URL works without configuring a Nix channel):
#
#   nix-shell -I nixpkgs=https://github.com/NixOS/nixpkgs/archive/nixos-unstable.tar.gz shell-river-newer.nix
{ pkgs ? import <nixpkgs> {} }:
if pkgs.lib.versionOlder pkgs.river.version "0.5.0"
then
  throw ''
    shell-river-newer.nix needs river >= 0.5.0 for river_touch_gestures_v1,
    but this nixpkgs has river ${pkgs.river.version}.  Point NIX_PATH at a
    newer nixpkgs, e.g.
    -I nixpkgs=https://github.com/NixOS/nixpkgs/archive/nixos-unstable.tar.gz
  ''
else import ./shell.nix { inherit pkgs; }

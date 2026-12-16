{ pkgs, lib }:

lib.makeScope pkgs.newScope (self: with self; {
  pwrbar = callPackage ./pwrbar { };
})

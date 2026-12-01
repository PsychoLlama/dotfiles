# Text a component states either inline or as a file. Each reader decides what a
# file means to it: sourced, linked, or read.
{ lib, types, ... }:

{
  vars.type = types.either types.path types.str;

  lib = {
    /**
      Whether text was given as a file: a path, a derivation, or a string
      holding an absolute path.

      # Type

      ```
      is-file :: Path | String -> Bool
      ```
    */
    is-file =
      text: lib.isPath text || lib.isDerivation text || (lib.isString text && lib.hasPrefix "/" text);
  };
}

# Speak: text to speech through the speakers, offline.
{
  user,
  types,
  root,
  self,
  define,
  ...
}:

let
  speak = self;
  t = types;
  inherit (user) home-manager;
in

{
  # The voice it speaks in, by Kokoro's name for it: `bm_lewis`.
  voice = define.fact {
    scope = user.scope;
    type = t.optional t.str;
    default = null;
  };

  unit = define.component {
    uses = {
      inherit (root.pkgs) custom;
      inherit (speak) voice;
    };

    provides =
      { custom, voice }:
      [
        (home-manager.module { home.packages = [ (custom.speak.override { inherit voice; }) ]; })
      ];
  };
}

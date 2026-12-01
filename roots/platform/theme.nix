# One color palette for the machine, read by the programs that draw with it.
# `nix-colors` and `stylix` cover the same ground, but each landed on the
# wrong side of what I wanted: one does too little, the other reaches into
# programs I would rather configure myself.
{
  types,
  root,
  self,
  define,
  ...
}:

let
  theme = self;
  t = types;
  inherit (root) host;
in

{
  # One half of a palette.
  vars.colors = {
    black = t.str;
    red = t.str;
    green = t.str;
    yellow = t.str;
    blue = t.str;
    magenta = t.str;
    cyan = t.str;
    white = t.str;
  };

  # The two halves of a base16 palette.
  palette = define.fact {
    scope = host.scope;
    allow-unread = true;

    type = {
      normal = theme.vars.colors;
      bright = theme.vars.colors;
    };
  };
}

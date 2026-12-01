# Nu run when something happens in the shell.
{
  types,
  root,
  define,
  ...
}:

let
  t = types;
  inherit (root) user;
in

{
  # Before each prompt is drawn.
  pre-prompt = define.collection (user.lib.optional { type = t.str; });
}

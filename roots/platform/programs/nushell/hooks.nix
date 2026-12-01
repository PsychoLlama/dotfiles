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
  pre-prompt = define.collection {
    scope = user.scope;
    type = t.str;
    allow-unread = true;
  };
}

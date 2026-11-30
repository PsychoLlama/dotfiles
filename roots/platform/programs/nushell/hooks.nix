# Nu run when something happens in the shell.
{
  types,
  root,
  define,
  ...
}:

let
  inherit (root) user;
in

{
  # Before each prompt is drawn.
  pre-prompt = define.collection {
    scope = user.scope;
    type = types.str;
    allow-unread = true;
  };
}

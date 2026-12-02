# Nu run when something happens in the shell.
{
  user,
  types,
  root,
  define,
  ...
}:

let
  t = types;
in

{
  # Before each prompt is drawn.
  pre-prompt = define.collection {
    scope = user.scope;
    type = t.str;
    allow-unread = true;
  };
}

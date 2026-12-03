# The keys a machine decrypts its secrets with.
{
  types,
  host,
  define,
  ...
}:

let
  t = types;
in

{
  # A private key on the machine.
  path = define.collection {
    scope = host.scope;
    type = t.str;
    allow-unread = true;
  };

  # The public half of one, which secrets are encrypted to.
  public-key = define.collection {
    scope = host.scope;
    type = t.str;
    allow-unread = true;
  };
}

{ ... }:
{
  flake.modules.homeManager."users/root" = { ... }:
# recommend using `hashedPassword`
{
  users.users.root.password = "";
}
  ;
}

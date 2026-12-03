{
  inputs,
  system,
  ...
}:
{
  home.packages = [
    inputs.helium.packages.${system}.default
  ];
}

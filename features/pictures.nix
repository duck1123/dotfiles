{
  homeManager =
    { pkgs, ... }:
    {
      home.packages = with pkgs; [
        digikam
        feh
        gimp
        viewnior
      ];
    };
}

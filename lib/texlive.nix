{ pkgs, config, ... }: {
  config = {
    home = {
      packages = with pkgs; [
        pkgs.pandoc
        pkgs.texliveFull
        # Good package, but 1GiB, and I use Typst these days.
        #haskellPackages.pandoc-crossref
        pkgs.typst
      ];
    };
  };
}

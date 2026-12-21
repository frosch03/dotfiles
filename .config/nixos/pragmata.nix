{ runCommand, unzip, requireFile }:

let
  name = "PragmataPro-${version}-ptikme.zip";
  version = "0.829";
in

  runCommand name {

    # Commercial font, not part of the repo. Add it to the store once with:
    #   nix-store --add-fixed sha256 /etc/nixos/static/binary-files/PragmataPro0.829-ptikme.zip
    src = requireFile {
      name = "PragmataPro0.829-ptikme.zip";
      sha256 = "0b1zyzh67fgjkx948m7f5gbvrnp7bzz830wlww2b1zg2q4w2qf7w";
      message = ''
        PragmataPro is not in the nix store. Add it with:
          nix-store --add-fixed sha256 /etc/nixos/static/binary-files/PragmataPro0.829-ptikme.zip
      '';
    };

    buildInputs = [ unzip ];
    } ''
      unzip $src

      install_path=$out/share/fonts/truetype/pragmatapro
      mkdir -p $install_path

      find -name "PragmataPro*.ttf" -exec mv {} $install_path \;
    ''
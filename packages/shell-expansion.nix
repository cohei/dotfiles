{ pkgs, pname }:

pkgs.writeShellApplication {
  name = pname;
  runtimeInputs = [ pkgs.coreutils ];
  text = ''
    {
      echo 'cat <<EOF' ; cat - ; echo 'EOF'
    } | bash
  '';
}

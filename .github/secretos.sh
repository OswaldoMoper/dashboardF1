#!/usr/bin/env bash
# Uso: secretos.sh <rango de commits>   (base..punta, o una sola referencia para todo su historial)
# Mira, commit a commit, lo que cada uno añade: la forma de un JWT, la cabecera de una clave privada PEM o una ruta llamada
# f1auth_token.json. Lo añadido y borrado dentro del rango también cuenta. Imprime commit, fichero y línea, nunca el valor.
# Sale con 0 si está limpio, 1 si encuentra algo y 2 si no ha podido mirarlo todo; un rango sin commits es un 2.
# Límites: no mira los mensajes de commit, ni un JWT en el nombre de un fichero, ni un secreto partido en varias líneas,
# comprimido o cifrado. Una fusión que deja un binario distinto del de sus padres es un 2.
set -u
export LC_ALL=C GIT_NO_REPLACE_OBJECTS=1
error() { echo "secretos: ERROR  $1" >&2; exit 2; }

[ $# -eq 1 ] && [ -n "$1" ] || error "uso: secretos.sh <rango de commits>"
superficial=$(git rev-parse --is-shallow-repository) || error "git no responde"
[ "$superficial" = false ] || error "al clon le falta historial (clon superficial)"
commits=$(git rev-list --end-of-options "$1" --) || error "git no entiende el rango $1"
[ -n "$commits" ] || error "el rango $1 no tiene commits"
total=$(wc -l <<<"$commits") || error "no se pueden contar los commits"

git -c core.quotePath=false diff-tree --stdin --always --root -r -c --raw -p -U0 --text --full-index --no-renames \
  --no-textconv --no-ext-diff --no-color --no-relative --src-prefix=a/ --dst-prefix=b/ <<<"$commits" |
  perl -e '
    use strict; use warnings;
    binmode STDIN; binmode STDOUT;
    my $total = shift;
    my $jwt = qr/eyJ[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{10,}/;
    my $clave = qr/-----BEGIN (?:[A-Z0-9]+ )*PRIVATE KEY/;
    my ($vistos, $hallazgos, $commit, $ruta, $linea, $nuevas, @viejas) = (0, 0, "", "", 0, 0);
    sub roto { print STDERR "secretos: $_[0]\n"; exit 2 }
    sub hallazgo {
      my ($donde, $que) = @_;
      $donde =~ s/$jwt/[oculto]/g;
      print "secretos: FALLA  commit ", substr($commit, 0, 12), "  $donde  $que\n";
      $hallazgos++;
    }
    while (my $l = <STDIN>) {
      chomp $l;
      if ($nuevas > 0 || grep { $_ > 0 } @viejas) {
        next if $l =~ /^\\/;
        my $n = @viejas;
        $l =~ /^([ +-]{$n})/ or roto("diff inesperado en $commit");
        my $marca = $1;
        my $borrada = $marca =~ /-/;
        for my $i (0 .. $n - 1) {
          $viejas[$i]-- if substr($marca, $i, 1) eq ($borrada ? "-" : " ");
        }
        next if $borrada;
        if ($marca !~ / /) {
          my $texto = substr($l, $n);
          $texto =~ tr/\0//d;
          hallazgo("$ruta:$linea", "forma de JWT") if $texto =~ $jwt;
          hallazgo("$ruta:$linea", "cabecera de clave privada") if $texto =~ $clave;
        }
        $linea++;
        $nuevas--;
      } elsif ($l =~ /^(@@+) ((?:-\d+(?:,\d+)? )+)\+(\d+)(?:,(\d+))? \1/) {
        my $antes = $2;
        ($linea, $nuevas) = ($3, defined $4 ? $4 : 1);
        @viejas = map { /,(\d+)/ ? $1 : 1 } split / /, $antes;
      } elsif ($l =~ /^(?:[0-9a-f]{40}|[0-9a-f]{64})$/) {
        ($commit, $ruta) = ($l, "");
        $vistos++;
      } elsif ($l =~ /^:+[0-7 ]+ [0-9a-f ]+ [A-Z]+\t(.*)$/) {
        my $nombre = $1;
        my ($modos) = $l =~ /^:+((?:[0-7]{6} )+)/;
        hallazgo($nombre, "ruta del token de F1TV") if $modos !~ /000000 $/ && $nombre =~ m{(?:^|["/])f1auth_token\.json"?$};
      } elsif ($l =~ /^\+\+\+ (.*?)\t?$/) {
        $ruta = $1;
        $ruta =~ s{^("?)b/}{$1};
      } elsif ($l !~ /^(?:$|\\ |--- |diff --|index |mode |old mode |new mode |new file mode |deleted file mode )/) {
        roto("diff inesperado en $commit");
      }
    }
    roto("diff cortado en $commit") if $nuevas > 0 || grep { $_ > 0 } @viejas;
    roto("vistos $vistos commits de $total") if $vistos != $total;
    exit($hallazgos ? 1 : 0);
  ' "$total"
estados=("${PIPESTATUS[@]}")

[ "${estados[0]}" -eq 0 ] || error "git diff-tree ha fallado (${estados[0]})"
case "${estados[1]}" in
  0) echo "secretos: limpio, $total commits" ;;
  1) echo "secretos: ROJO; si es un secreto de verdad, hay que revocarlo: borrarlo en otro commit no basta" >&2; exit 1 ;;
  *) error "no se ha podido leer el diff entero (${estados[1]})" ;;
esac

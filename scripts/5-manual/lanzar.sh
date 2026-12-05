#!/usr/bin/env bash
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
if [[ ${1:-} == --help || $# == 0 ]]; then
    printf '%s\n' 'Uso: bash lanzar.sh EN|ES|CA 5A|5B|5C|5D|5E /ruta/al/modulo/saRa' \
        'Verifica el módulo instalado y abre una copia privada del fixture. No instala el JMO.'
    exit 0
fi
if [[ $# != 3 || ! $1 =~ ^(EN|ES|CA)$ || ! $2 =~ ^5[A-E]$ ]]; then
    printf '%s\n' 'Indica idioma EN|ES|CA, comprobación 5A–5E y ruta del módulo instalado.' >&2
    exit 2
fi
lang=${1,,}
block=$2
ext=omv
if [[ $block == 5C ]]; then ext=csv; fi
(
    cd "$root"
    awk -v fixture="fixtures/$block-$lang.$ext" '
        $2 == "saRa-b2cc623.jmo" || $2 == fixture { print; n++ }
        END { if (n != 2) exit 1 }
    ' SHA256SUMS | sha256sum --check --quiet
)
python3 - "$root/saRa-b2cc623.jmo" "$3" <<'PY'
from pathlib import Path
import sys
from zipfile import ZipFile

with ZipFile(sys.argv[1]) as archive:
    module = Path(sys.argv[2])
    expected = {name.removeprefix("saRa/"): name for name in archive.namelist()
                if name.startswith("saRa/") and not name.endswith("/")}
    actual = {str(path.relative_to(module)) for path in module.rglob("*") if path.is_file()}
    if not expected or expected.keys() != actual:
        sys.exit("El módulo instalado no presenta el inventario exacto del JMO b2cc623.")
    for relative, name in expected.items():
        if (module / relative).read_bytes() != archive.read(name):
            sys.exit(f"El módulo instalado difiere del JMO en {relative}.")
PY
# Flatpak uses a private /tmp. Mount only the new session directory.
profile_parent="$HOME/.var/app/org.jamovi.jamovi/data/saRa-validation"
mkdir -p -- "$profile_parent"
work=$(mktemp -d "$profile_parent/manual-5.XXXXXXXX")
fixture="$work/$block-$lang.$ext"
cp -- "$root/fixtures/$block-$lang.$ext" "$fixture"
chmod u+w "$fixture"
printf 'Copia de trabajo: %s\n' "$fixture"
flatpak run --filesystem="$work" org.jamovi.jamovi "$fixture"

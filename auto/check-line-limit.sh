#!/usr/bin/env bash
# cl-obelisk — verifica del limite di 800 righe per file.
# Uso: ./auto/check-line-limit.sh [radice]
# Esce con 1 se almeno un file supera il limite.
# Eccezioni: docs/piano.org (piano, deve essere completo) e quicklisp.lisp
# (bootstrap esterno scaricato dalla CI, non fa parte del progetto).

set -euo pipefail

LIMITE=800
root="${1:-$(cd "$(dirname "$0")/.." && pwd)}"
status=0

while IFS= read -r -d '' file; do
    righe=$(wc -l < "$file")
    if (( righe > LIMITE )); then
        printf 'ERRORE: %s ha %d righe (limite %d)\n' \
            "${file#"$root"/}" "$righe" "$LIMITE" >&2
        status=1
    fi
done < <(find "$root" -path "$root/.git" -prune -o -type f \
    \( -name '*.lisp' -o -name '*.asd' -o -name '*.org' \
       -o -name '*.el' -o -name '*.sh' \) \
    ! -path "$root/docs/piano.org" \
    ! -name 'quicklisp.lisp' -print0)

if (( status == 0 )); then
    printf 'OK: tutti i file rispettano il limite di %d righe (piano escluso).\n' "$LIMITE"
fi

exit "$status"

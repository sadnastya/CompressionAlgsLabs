#!/usr/bin/env bash
# Сравнение степени сжатия: lab1, xz над lab1, xz над CSV, lab3.
#   ./compare3.sh <исходный.csv> <файл lab1 .bin> <файл lab3 .bin>
set -euo pipefail
CSV="$1"; LAB1="$2"; LAB3="$3"

ORIG=$(stat -c %s "$CSV")
row() { awk -v n="$1" -v s="$2" -v o="$ORIG" 'BEGIN { printf "%-28s %14d байт   %.3f\n", n, s, o / s }'; }

row "исходный CSV" "$ORIG"
row "формат lab1" "$(stat -c %s "$LAB1")"
echo "xz над форматом lab1..." >&2
row "xz над форматом lab1" "$(xz -c "$LAB1" | wc -c)"
echo "xz над исходным CSV (несколько минут)..." >&2
row "xz над исходным CSV" "$(xz -c "$CSV" | wc -c)"
row "формат lab3" "$(stat -c %s "$LAB3")"

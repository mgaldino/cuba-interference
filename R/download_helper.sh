#!/bin/bash
# usage: download_helper.sh <manifest.tsv> <destdir>; manifest = file<TAB>url
UA="Mozilla/5.0"; cd "$2" || exit 1
while IFS=$'\t' read -r f u; do [ -z "$f" ] && continue; [ -s "$f" ] && { echo "have $f"; continue; }
 ( curl -sSL -A "$UA" -m 110 -o "$f" -w "%{http_code} %{size_download} %{content_type} $f\n" "$u" 2>&1 | tail -1 ) & done < "$1"; wait

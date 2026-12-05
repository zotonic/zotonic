#!/bin/sh
# Run inside the development image with the media-text fixtures at /fixtures.
set -eu
xberg --version
for extension in pdf docx xlsx pptx; do
    case "$extension" in
        pdf) marker=Page1Sentinel ;;
        docx) marker=TableCellSentinel ;;
        xlsx) marker=import_xlsx_test_nr1 ;;
        pptx) marker=Slide1Sentinel ;;
    esac
    text=$(xberg extract --no-config-discovery --ocr false --no-cache true \
        --extract-images false --quality false --max-threads 2 \
        --content-format plain --format text "/fixtures/sample.$extension")
    printf '%s\n' "$text" | grep -F "$marker" >/dev/null
done
echo 'Xberg PDF and Office extraction passed.'

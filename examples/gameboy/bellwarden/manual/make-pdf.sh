#!/bin/sh
# Print manual.html as ../manual.pdf, with Chrome or Chromium; set CHROME if it has another name.
cd "$(dirname "$0")" || exit 1
"${CHROME:-google-chrome}" --headless --disable-gpu --no-pdf-header-footer --generate-pdf-document-outline \
  $CHROME_FLAGS --print-to-pdf=../manual.pdf "file://$PWD/manual.html"

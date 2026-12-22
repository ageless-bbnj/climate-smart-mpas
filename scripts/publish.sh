#!/bin/sh
# Copies the website into docs/, the folder GitHub Pages serves.
#   sh scripts/publish.sh
# Then commit and push. Run this after every change to index.html, styles.css,
# app.js or assets/.
set -e
cd "$(dirname "$0")/.."
cp index.html styles.css app.js docs/
rsync -a --delete --exclude .DS_Store assets/ docs/assets/
touch docs/.nojekyll
echo "docs/ is up to date"

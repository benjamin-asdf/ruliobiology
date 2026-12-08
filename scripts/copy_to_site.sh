#!/bin/sh
# Copies the rendered evolvability and recombination posts into the website's static/ruliobiology/,
# keeping their directory names so the relative links between them still work.
# Deploying the website is a separate step (its own publish.sh).
set -eu
cd "$(dirname "$0")/.."
site=${SITE:-$HOME/repos/faster-than-light-memes}
dst="$site/static/ruliobiology"
mkdir -p "$dst"
for post in 03-evolvability-0 03-evolvability-1 03-evolvability-2 04-recombination-schemes; do
	rsync -a --delete "posts/$post/" "$dst/$post/"
done
echo "copied to $dst"

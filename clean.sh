#!/bin/sh

if [ -d doc ]; then rm -rf doc; fi
find . -name compiled -type d -execdir rm -rf \{\} \;
find . -name '*.exe' -type f -execdir rm \{\} \;
find . -name '*.zip' -type f -execdir rm \{\} \;
find . -name '*.zip.CHECKSUM' -type f -execdir rm \{\} \;

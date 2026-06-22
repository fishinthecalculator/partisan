#!/usr/bin/env bash

set -eux

rm -rfv build-aux/ Makefile.am configure.ac pre-inst-env.in

# hall clean -x
hall build -xf

# Cleanup unused hall artifacts
rm -fr HACKING README README.org partisan/hconfig.scm guix.scm ChangeLog AUTHORS NEWS INSTALL

# Restore some files somehome hall does not recognize.
git checkout -- guix.scm

# Fix configure.ac: hall defaults to gnu but we are foreign
sed -E -i 's/^(AM_INIT_AUTOMAKE\(\[.*) gnu (.*\]\))$/\1 foreign \2/' configure.ac

exit 0

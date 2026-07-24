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

# Fix Makefile.am: add tests/fixtures to the test driver load path.
# shellcheck disable=SC2016
sed -E -i 's|^AM_TESTS_ENVIRONMENT = abs_top_srcdir="\$\(abs_top_srcdir\)"$|AM_TESTS_ENVIRONMENT = abs_top_srcdir="$(abs_top_srcdir)" GUILE_LOAD_PATH="$(abs_top_srcdir)/tests/fixtures$${GUILE_LOAD_PATH:+:}$${GUILE_LOAD_PATH}"|' Makefile.am

exit 0

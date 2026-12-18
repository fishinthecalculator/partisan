#!/usr/bin/env bash

set -eux

rm -rfv build-aux/ Makefile.am configure.ac pre-inst-env.in

# hall clean -x
hall build -xf

# Cleanup unused hall artifacts
rm -fr HACKING README README.org partisan/hconfig.scm build-aux/test-driver.scm guix.scm ChangeLog AUTHORS NEWS INSTALL

# Restore some files somehome hall does handle correctly.
git checkout -- guix.scm

# Restore our changes to the test runner.
git checkout -- build-aux/test-driver.scm

# Fix configure.ac: hall defaults to gnu but we are foreign
sed -E -i 's/^(AM_INIT_AUTOMAKE\(\[.*) gnu (.*\]\))$/\1 foreign \2/' configure.ac

# Fix configure.ac: require guile-quickcheck with the shrinking patch.
sed -i 's|^GUILE_MODULE_REQUIRED(\[json\])$|&\n# The property tests need the shrinking patch in\n# .guix/patches/guile-quickcheck-shrinking.patch.\nGUILE_MODULE_REQUIRED_EXPORT([(quickcheck rng)], [make-rng-tape])|' configure.ac

# Fix Makefile.am: add tests/fixtures to the test driver load path.
# shellcheck disable=SC2016
sed -E -i 's|^AM_TESTS_ENVIRONMENT = abs_top_srcdir="\$\(abs_top_srcdir\)"$|AM_TESTS_ENVIRONMENT = abs_top_srcdir="$(abs_top_srcdir)" GUILE_LOAD_PATH="$(abs_top_srcdir)/tests/fixtures$${GUILE_LOAD_PATH:+:}$${GUILE_LOAD_PATH}"|' Makefile.am

# Drive the (customized) test-driver.scm in verbose mode so it streams each
# test name and its outcome instead of only the per-file summary.
sed -i 's|^# Tell .build-aux/test-driver.scm. to display only source file names,$|# Tell build-aux/test-driver.scm to stream each test name and its outcome,|' Makefile.am
sed -i 's|^# not indivdual test names.$|# not just the per-file summary.|' Makefile.am
sed -i 's|^AM_SCM_LOG_DRIVER_FLAGS = --brief=yes$|AM_SCM_LOG_DRIVER_FLAGS = --brief=no|' Makefile.am

# Fix Makefile.am: add the release-time tests after the clean-go target.
SLOW_TARGETS=$(cat <<'EOF'

# Release-time tests, which take hours: long property campaigns and an
# AFL++ campaign.  'check' does not depend on them, so the package build
# never runs them.
SLOW_PROPERTY_TESTS = tests/simulation.scm
SLOW_PROPERTY_CASES = 2000

# The AFL++ campaign lives in AFL_OUTPUT, so the next run resumes it.
AFL_SECONDS = 14400
AFL_OUTPUT = afl-read-table

check-slow: check-slow-properties check-slow-afl

check-slow-properties:
	PARTISAN_TESTS=$(SLOW_PROPERTY_CASES) \
	  $(MAKE) $(AM_MAKEFLAGS) check TESTS="$(SLOW_PROPERTY_TESTS)"

check-slow-afl: $(GOBJECTS)
	$(top_builddir)/pre-inst-env $(GUILE) --no-auto-compile -s \
	  $(abs_top_srcdir)/etc/fuzz/afl-read-table.scm \
	  $(AFL_OUTPUT) $(AFL_SECONDS)

.PHONY: check-slow check-slow-properties check-slow-afl
EOF
)
export SLOW_TARGETS
awk '{ print } /^\.PHONY: clean-go$/ { print ENVIRON["SLOW_TARGETS"] }' \
    Makefile.am > Makefile.am.new
mv Makefile.am.new Makefile.am

exit 0

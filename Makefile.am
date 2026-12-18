bin_SCRIPTS = scripts/parti

nodist_noinst_SCRIPTS = pre-inst-env

GOBJECTS = $(SOURCES:%.scm=%.go)

moddir=$(prefix)/share/guile/site/$(GUILE_EFFECTIVE_VERSION)
godir=$(libdir)/guile/$(GUILE_EFFECTIVE_VERSION)/site-ccache
ccachedir=$(libdir)/guile/$(GUILE_EFFECTIVE_VERSION)/site-ccache

nobase_dist_mod_DATA = $(SOURCES) $(NOCOMP_SOURCES)
nobase_go_DATA = $(GOBJECTS)

# Make sure source files are installed first, so that the mtime of
# installed compiled files is greater than that of installed source
# files.  See
# <http://lists.gnu.org/archive/html/guile-devel/2010-07/msg00125.html>
# for details.
guile_install_go_files = install-nobase_goDATA
$(guile_install_go_files): install-nobase_dist_modDATA

GUILE_WARNINGS = -Wunbound-variable -Warity-mismatch -Wformat
SUFFIXES = .scm .go
.scm.go:
	$(AM_V_GEN)$(top_builddir)/pre-inst-env $(GUILE_TOOLS) compile $(GUILE_TARGET) $(GUILE_WARNINGS) -o "$@" "$<"

SOURCES = partisan/parted/errors.scm \
          partisan/parted.scm \
          partisan/topology/errors.scm \
          partisan/topology.scm \
          partisan/storage.scm \
          partisan/errors.scm \
          partisan/schema/fields.scm \
          partisan/schema/summary.scm \
          partisan/schema.scm \
          partisan/utils.scm \
          partisan/discovery.scm \
          partisan/runtime.scm \
          partisan/log.scm \
          partisan/introspection.scm \
          partisan/tools/util-linux.scm \
          partisan/tools/coreutils.scm \
          partisan/tools/e2fsprogs.scm \
          partisan/tools/xfsprogs.scm \
          partisan/tools/btrfs-progs.scm \
          partisan/tools/dosfstools.scm \
          partisan/plan.scm \
          partisan/types/disk.scm \
          partisan/types/partition.scm \
          partisan/types/gpt/errors.scm \
          partisan/types/gpt.scm \
          partisan/types/filesystem.scm \
          partisan/types/swap.scm \
          partisan/types/btrfs/errors.scm \
          partisan/types/btrfs.scm \
          partisan/load.scm \
          partisan/cli/explain.scm \
          partisan/cli.scm

TESTS = tests/parted.scm \
        tests/topology.scm \
        tests/storage.scm \
        tests/schema.scm \
        tests/schema/fields.scm \
        tests/runtime.scm \
        tests/discovery.scm \
        tests/types/disk.scm \
        tests/types/partition.scm \
        tests/types/gpt.scm \
        tests/types/filesystem.scm \
        tests/types/filesystem-invariant.scm \
        tests/types/swap.scm \
        tests/types/btrfs.scm \
        tests/types/discovery.scm \
        tests/tools/util-linux.scm \
        tests/load.scm \
        tests/explain.scm \
        tests/cli.scm \
        tests/utils.scm \
        tests/simulation.scm \
        tests/log-writes.scm

TEST_EXTENSIONS = .scm
SCM_LOG_DRIVER =                                \
  $(top_builddir)/pre-inst-env                  \
  $(GUILE) --no-auto-compile -e main            \
      $(top_srcdir)/build-aux/test-driver.scm

# Tell build-aux/test-driver.scm to stream each test name and its outcome,
# not just the per-file summary.
AM_SCM_LOG_DRIVER_FLAGS = --brief=no

AM_SCM_LOG_FLAGS = --no-auto-compile -L "$(top_srcdir)"

AM_TESTS_ENVIRONMENT = abs_top_srcdir="$(abs_top_srcdir)" GUILE_LOAD_PATH="$(abs_top_srcdir)/tests/fixtures$${GUILE_LOAD_PATH:+:}$${GUILE_LOAD_PATH}"

info_TEXINFOS = 

EXTRA_DIST = README.md \
             COPYING \
             tests/helpers/runtime.scm \
             tests/helpers/files.scm \
             tests/helpers/cli.scm \
             tests/helpers/generators.scm \
             tests/helpers/quickcheck.scm \
             tests/helpers/simulator.scm \
             tests/helpers/types/gpt.scm \
             tests/helpers/types/swap.scm \
             tests/data/layout-vps.scm \
             tests/data/layout-vps-broken.scm \
             tests/fixtures/partisan/types/test-partition.scm \
             tests/fixtures/partisan/types/test-disk.scm \
             tests/fixtures/partisan/types/test-renamed.scm \
             tests/fixtures/discovery/maddy-ferguson \
             tests/fixtures/discovery/types/broken.scm \
             tests/fixtures/discovery/types/laura-palmer.scm \
             tests/fixtures/discovery/types/leland-palmer.scm \
             tests/fixtures/discovery/types/mike.scm \
             tests/fixtures/discovery/types/notes.txt \
             tests/fixtures/discovery/types/unbound.scm \
             tests/fixtures/discovery/types/sub/dale-cooper.scm \
             partisan/tests/log-writes.scm \
             etc/fuzz/read-table.scm \
             etc/fuzz/afl-read-table.scm \
             pre-inst-env.in \
             guix.scm \
             .guix-channel \
             .guix-authorizations \
             hall.scm \
             manifest.scm \
             .guix/modules/guix-partisan.scm \
             Makefile.am \
             build-aux/test-driver.scm \
             build-aux/test-driver.scm \
             $(TESTS)

ACLOCAL_AMFLAGS = -I m4

AM_DISTCHECK_DVI_TARGET = info # Disable DVI as part of distcheck

clean-go:
	-$(RM) $(GOBJECTS)
.PHONY: clean-go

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

CLEANFILES =					\
  $(BUILT_SOURCES)				\
  $(GOBJECTS)					\
  $(TESTS:tests/%.scm=%.log)

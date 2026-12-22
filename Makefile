# Makefile for Trndi — simple wrapper around lazbuild
# Usage examples:
#   make              -> release build (default)
#   make debug        -> debug build
#   make release      -> release build
#   make run-single   -> build and run Trndi with --no-multi (no account picker)
#   make run-debug    -> debug build, then run Trndi
#   make test         -> build and run tests (runner spawns an in-process Pascal test server)
#   make test-noserver-> build and run console tests, skipping the embedded test server (TRNDI_NO_TESTSERVER=1)
#   make ide-libs     -> copy the QuickJS libraries to the project root (for Lazarus IDE runs)
#   make clean        -> remove build artifacts
#   make distclean    -> clean, plus binaries, logs, heaptrc, unit output dirs and Lazarus backups
#   make install      -> install binary to /usr/local/bin (requires sudo)
#   make list-modes   -> list available build modes from Trndi.lpi

LAZBUILD ?= lazbuild

# On native Windows (when running Make under Windows, e.g., via cmd or MSYS),
# prefer an installed Lazarus at C:/lazarus/lazbuild.exe if it exists.
# This lets users run the Makefile from a Windows prompt without having
# lazbuild on PATH but installed in the standard Lazarus location.
ifeq ($(OS),Windows_NT)
  ifneq ($(wildcard C:/lazarus/lazbuild.exe),)
    LAZBUILD := C:/lazarus/lazbuild.exe
  endif
endif

# Unix: two common installs never put lazbuild on PATH. The macOS installer
# leaves it in /Applications/lazarus, and fpcupdeluxe keeps its whole toolchain
# under ~/fpcupdeluxe (Linux, BSD and macOS alike). Try those, in that order,
# when LAZBUILD was not set explicitly and no lazbuild is on PATH. The
# fpcupdeluxe copy needs no --pcp: lazbuild reads the lazarus.cfg fpcupdeluxe
# writes next to it, which carries the primary-config-path.
ifneq ($(OS),Windows_NT)
  ifeq ($(origin LAZBUILD),file)
    ifeq ($(shell command -v lazbuild 2>/dev/null),)
      LAZBUILD_CANDIDATES := /Applications/lazarus/lazbuild $(HOME)/fpcupdeluxe/lazarus/lazbuild
      LAZBUILD_FOUND := $(firstword $(wildcard $(LAZBUILD_CANDIDATES)))
      ifneq ($(LAZBUILD_FOUND),)
        LAZBUILD := $(LAZBUILD_FOUND)
      endif
    endif
  endif
endif

LPI ?= Trndi.lpi
TEST_LPI ?= tests/TrndiTest.lpi
OUTDIR ?= build
# WIDGETSET is defaulted per-OS below (and finally to qt6); it must not be
# assigned here, or the per-OS '?=' defaults would all become no-ops.

# Compiled-in resource bundles (.lrs) and the tool that (re)generates them.
# The .lrs files are committed and compiled via {$I ...}, so a build never needs
# lazres — it is only used by the 'assets'/'check-assets' targets. Discover it on
# PATH, then in a system Lazarus install, then next to lazbuild (Windows layout).
# lazres lives in Lazarus' tools/ dir, a sibling of lazbuild. Resolve it from
# lazbuild's real path first (handles system + custom installs), then PATH, then
# common locations and the Windows layout next to lazbuild.exe.
LAZRES ?= $(shell \
  lb=$$(command -v $(LAZBUILD) 2>/dev/null); \
  if [ -n "$$lb" ] && [ -x "$$(dirname "$$(readlink -f "$$lb")")/tools/lazres" ]; then \
    echo "$$(dirname "$$(readlink -f "$$lb")")/tools/lazres"; \
  else \
    command -v lazres 2>/dev/null || ls /usr/lib/lazarus/*/tools/lazres /usr/share/lazarus/*/tools/lazres 2>/dev/null | head -n1 || ls "$(dir $(LAZBUILD))tools/lazres" "$(dir $(LAZBUILD))tools/lazres.exe" 2>/dev/null | head -n1; \
  fi)
# CareLink login helper: source files -> generated resource (in repo-root assets/).
CARELINK_ASSET_LRS  = assets/carelink_assets.lrs
CARELINK_ASSET_SRCS = tools/carelink-login/carelink-login.mjs tools/carelink-login/package.json tools/carelink-login/package-lock.json

# Web dashboard: the page served at GET / by the embedded web API, compiled in
# as one string constant. Edit the .html and regenerate the .inc (both are
# committed). tools/gen-dashboard.awk holds the format; make.ps1 mirrors it.
DASHBOARD_HTML = assets/web_dashboard.html
DASHBOARD_INC  = inc/web_dashboard.inc
DASHBOARD_GEN  = tools/gen-dashboard.awk
# Formatter config for FPC's ptop, generated from JCFSettings.xml (see 'make ptop').
JCF_SETTINGS = JCFSettings.xml
PTOP_CFG     = ptop.cfg
# Translation catalogs. 'lang-check' audits these; no target ever writes to lang/
# — see the comment on lang-check for why generating them is deliberately manual.
POT          = lang/Trndi.pot
MSGFMT      ?= msgfmt
# BUILD_MODE is a short hint (Release/Debug) for backward compatibility
# BUILD_MODE_NAME is the actual project build-mode name as seen in Trndi.lpi
BUILD_MODE ?= Release
BUILD_MODE_NAME = Extensions ($(BUILD_MODE))
CPU_FLAG ?=

# Optional binary stripping (primarily for Linux release builds).
# Lazarus/FPC build-modes sometimes embed debug info; stripping makes binaries much smaller.
STRIP ?= strip
STRIP_RELEASE ?=

# Auto-detect OS and pick appropriate default build-mode
ifeq ($(OS),Windows_NT)
  UNAME_S := Windows_NT
else
  UNAME_S := $(shell uname -s)
endif
IS_MINGW := $(findstring MINGW,$(UNAME_S))
IS_CYGWIN := $(findstring CYGWIN,$(UNAME_S))

# Linux: prefer Qt6 builds; when multiple Qt6 release modes exist prefer the Extensions variant
ifeq ($(UNAME_S),Linux)
  WIDGETSET ?= qt6
	# On Linux, prefer the generic project modes if they exist; --widgetset=qt6 controls the LCL backend.
	# This avoids having to maintain widgetset-specific modes just to get correct Release flags.
	STRIP_RELEASE ?= 1

# macOS: prefer native Release builds (Extensions); default to Cocoa widgetset
else ifeq ($(UNAME_S),Darwin)
  WIDGETSET ?= cocoa

# Windows (MSYS/Cygwin): prefer native Release builds (Extensions)
else ifneq ($(IS_MINGW),)

else ifneq ($(IS_CYGWIN),)

# Fallback: use qt6 if requested, otherwise No Ext
else
  ifeq ($(WIDGETSET),qt6)
  else
    ifeq ($(BUILD_MODE),Debug)
    else
    endif
  endif
endif

# Fallback for hosts not handled above (and for the Windows branches).
WIDGETSET ?= qt6

# Prebuilt QuickJS engine + ABI shim for this host. The directory name matches
# FPC's $(TargetCPU)-$(TargetOS), which is what the .lpi library path expands to
# (note that macOS reports arm64 where FPC says aarch64). QJS_LIBS is the glob
# used to copy the libraries next to a binary that has to load them.
#
# The globs name the two libraries rather than sweeping the directory (*.so*,
# *.dll, ...). That directory is also on the .lpi linker search path, and
# stage-qjs-libs copies into tests/, which is the tests' link working directory
# -- so anything that lands in it is staged next to the test binary and picked
# up by the *next* link. A stray libcurl.so committed there once made every
# `make test` after the first fail to link on distros whose curl is not built
# against librtmp (Fedora), while linking fine on Ubuntu, where it is. Naming
# the files keeps that class of accident out of the build entirely.
#
# QJS_LIBS holds several patterns, so every use must go through
# $(addprefix $(QJS_DIR)/,$(QJS_LIBS)) -- a plain $(QJS_DIR)/$(QJS_LIBS)
# prefixes only the first one, leaving the rest to glob against the current
# directory, match nothing, and be silently dropped by the recipe's error
# suppression. Non-matching patterns are otherwise harmless.
#
# The CPU half follows the *target*: an explicit CPU_FLAG (--cpu=<name>, the
# same value lazbuild gets, so the .lpi resolves the same directory) wins over
# the host detection below. Without that a cross build staged the host's
# libraries beside a binary linked against the target's.
QJS_CPU_FLAG := $(patsubst --cpu=%,%,$(filter --cpu=%,$(CPU_FLAG)))
ifeq ($(OS),Windows_NT)
  # PROCESSOR_ARCHITECTURE is what the *current process* runs as, which is the
  # right question: an x64 toolchain emulated on Windows on ARM builds an x64
  # Trndi.exe and needs the x64 libraries beside it, and reports AMD64 here.
  # Only a native ARM64 shell says ARM64, and only then is aarch64-win64 what
  # the .lpi will look for ($(TargetCPU)-$(TargetOS)).
  ifeq ($(PROCESSOR_ARCHITECTURE),ARM64)
    QJS_HOST_CPU := aarch64
  else
    QJS_HOST_CPU := x86_64
  endif
  QJS_OS := win64
  QJS_LIBS := libqjs*.dll libtqshim*.dll tqshim*.dll
else ifeq ($(UNAME_S),Darwin)
  QJS_HOST_CPU := $(shell uname -m | sed s/arm64/aarch64/)
  QJS_OS := darwin
  QJS_LIBS := libqjs*.dylib libtqshim*.dylib
else ifeq ($(UNAME_S),FreeBSD)
  # FPC names the target x86_64-freebsd where uname -m says amd64.
  QJS_HOST_CPU := $(shell uname -m | sed -e s/amd64/x86_64/ -e s/arm64/aarch64/)
  QJS_OS := freebsd
  QJS_LIBS := libqjs.so* libtqshim.so*
else ifeq ($(UNAME_S),Haiku)
  # x86_64 matches, but Haiku reports 32-bit x86 as BePC and 64-bit ARM as
  # arm64, where FPC (and so this directory) says i386 and aarch64.
  QJS_HOST_CPU := $(shell uname -m | sed -e s/BePC/i386/ -e s/arm64/aarch64/)
  QJS_OS := haiku
  QJS_LIBS := libqjs.so* libtqshim.so*
else
  QJS_HOST_CPU := $(shell uname -m)
  QJS_OS := linux
  QJS_LIBS := libqjs.so* libtqshim.so*
endif
QJS_CPU := $(or $(QJS_CPU_FLAG),$(QJS_HOST_CPU))
QJS_DIR := externals/quickjs/prebuilt/$(QJS_CPU)-$(QJS_OS)

# Stage the QuickJS engine and its ABI shim next to a binary that has to load
# them. $(1) is a space-separated list of destination directories (globs are
# allowed; missing ones are skipped). The unversioned SONAME symlinks are not
# tracked in git, so the libqjs.so -> libqjs.so.0 -> libqjs.so.<ver> chain is
# recreated after copying. Used by 'build' for $(OUTDIR) and by 'ide-libs' for
# the project root.
# Where 'build' stages them: beside the executable in $(OUTDIR), and inside a
# macOS bundle's Contents/MacOS. Empty for a No Ext build, which links no engine.
# Haiku's runtime_loader does not search the executable's own directory: its
# default LIBRARY_PATH is "%A/lib" -- a lib/ subdirectory beside the app --
# followed by the system paths. Staging there is now a belt rather than the
# mechanism: Trndi.lpi's rpath works on Haiku once the dollar is escaped (see
# externals/quickjs/README.md), verified by loading libqjs from beside a binary
# run from elsewhere. It is kept because it is what made Haiku work at all
# while that rpath was silently empty. Empty everywhere else, where the
# libraries go beside the binary.
ifeq ($(UNAME_S),Haiku)
  QJS_LIBSUBDIR := lib
endif

QJS_BUILD_DESTS = "$(OUTDIR)" "$(OUTDIR)"/*.app/Contents/MacOS
ifneq ($(QJS_LIBSUBDIR),)
  QJS_BUILD_DESTS += "$(OUTDIR)/$(QJS_LIBSUBDIR)"
endif
ifeq ($(BUILD_MODE_NAME),No Ext)
  QJS_BUILD_DESTS =
endif

# Test-binary staging targets, same idea: tests/ plus tests/lib on Haiku.
QJS_TEST_DESTS = tests $(if $(QJS_LIBSUBDIR),tests/$(QJS_LIBSUBDIR))

# Staging must prove both library families actually landed, not merely that
# nothing broken did. The loop below that checks for empty/dangling files is
# negative-only: with nothing copied at all, every pattern stays literal, each
# iteration skips, and "Copied QuickJS libraries" is printed regardless. cp's
# own failure cannot be relied on either, since its errors are suppressed so a
# non-matching pattern stays harmless. That combination once let a staging bug
# through to a test binary that died at startup on a missing libtqshim.so, so
# the engine and the shim are each asserted present and non-empty afterwards --
# including tqshim.dll, which Windows ships without the lib prefix.
define stage-qjs-libs
	@if [ -d "$(QJS_DIR)" ]; then \
	  for dest in $(1); do \
	    case "$$dest" in \
	      *[*?]*) [ -d "$$dest" ] || continue ;; \
	      *) mkdir -p "$$dest" ;; \
	    esac; \
	    if ls $(QJS_DIR)/libqjs.so.[0-9]*.[0-9]*.[0-9]* >/dev/null 2>&1; then \
	      rm -f "$$dest"/libqjs.so "$$dest"/libqjs.so.[0-9]*; \
	    fi; \
	    rm -f "$$dest"/libqjs.dylib "$$dest"/libtqshim.dylib; \
	    cp -P $(addprefix $(QJS_DIR)/,$(QJS_LIBS)) "$$dest/" 2>/dev/null || true; \
	    real=$$(cd "$$dest" && ls libqjs.so.[0-9]*.[0-9]*.[0-9]* 2>/dev/null | head -1); \
	    if [ -n "$$real" ]; then \
	      ( cd "$$dest" && ln -sf "$$real" libqjs.so.0 && ln -sf libqjs.so.0 libqjs.so ); \
	    fi; \
	    for f in "$$dest"/libqjs.* "$$dest"/libtqshim.* "$$dest"/tqshim.*; do \
	      [ -e "$$f" ] || continue; \
	      [ -s "$$f" ] || { echo "ERROR: $$f is empty or dangling - the QuickJS libraries in $(QJS_DIR) are broken; rebuild them with externals/quickjs/build.sh"; exit 1; }; \
	    done; \
	    engine=''; shim=''; \
	    for f in "$$dest"/libqjs.so* "$$dest"/libqjs.dylib "$$dest"/libqjs.dll; do \
	      if [ -s "$$f" ]; then engine="$$f"; break; fi; \
	    done; \
	    for f in "$$dest"/libtqshim.so* "$$dest"/libtqshim.dylib "$$dest"/libtqshim.dll "$$dest"/tqshim.dll; do \
	      if [ -s "$$f" ]; then shim="$$f"; break; fi; \
	    done; \
	    [ -n "$$engine" ] || { echo "ERROR: no QuickJS engine library staged in $$dest (QJS_LIBS='$(QJS_LIBS)' matched nothing in $(QJS_DIR))"; exit 1; }; \
	    [ -n "$$shim" ] || { echo "ERROR: no QuickJS ABI shim staged in $$dest (QJS_LIBS='$(QJS_LIBS)' matched nothing in $(QJS_DIR)); the shim ships as libtqshim.so/.dylib or tqshim.dll"; exit 1; }; \
	    echo "Copied QuickJS libraries to $$dest"; \
	  done; \
	else \
	  echo "Warning: $(QJS_DIR) missing; extensions will fail to start. Build it with externals/quickjs/build.sh"; \
	fi
endef

# libgcc search path. FPC links -lgcc on Linux, but libgcc.a lives in GCC's
# version-specific directory (/usr/lib/gcc/<triple>/<major>/), which ld does not
# search on its own. Distributions that ship an -Fl line for it in /etc/fpc.cfg
# link fine; where that line is missing (Fedora) the build dies with
# "cannot find -lgcc". Ask the installed compiler where the file is rather than
# hardcoding a version — a GCC major upgrade then needs no change here.
#
# Set LIBGCC_DIR= (empty) to opt out, or LIBGCC_DIR=/some/path to override.
# Empty when gcc is absent or prints a path that does not exist, which leaves
# the lazbuild command line exactly as it was before.
ifeq ($(UNAME_S),Linux)
  GCC ?= gcc
  LIBGCC_DIR ?= $(shell f=$$($(GCC) -print-libgcc-file-name 2>/dev/null); \
    [ -n "$$f" ] && [ -f "$$f" ] && dirname "$$f")
endif
LIBGCC_FLAGS := $(if $(strip $(LIBGCC_DIR)),--opt=-Fl$(strip $(LIBGCC_DIR)))

# macOS linker. Apple's ld from Xcode/CLT 27 refuses the Objective-C method
# lists FPC 3.2.x emits ("malformed method list atom"), and -ld_classic no
# longer exists, so when LLVM's ld64.lld is installed (brew install lld) link
# through it instead: -FD makes FPC run tools/darwin-lld/ld, a shim that
# translates the few ld64-only flags and execs $(LD64_LLD). Without ld64.lld
# the build uses Apple's ld as before.
#
# Set LD64_LLD= (empty) to opt out, or LD64_LLD=/some/ld64.lld to override.
ifeq ($(UNAME_S),Darwin)
  LD64_LLD ?= $(shell command -v ld64.lld 2>/dev/null || \
    ls /opt/homebrew/bin/ld64.lld /usr/local/bin/ld64.lld 2>/dev/null | head -n1)
  export LD64_LLD
endif
DARWIN_LD_FLAGS := $(if $(strip $(LD64_LLD)),--opt=-FD$(CURDIR)/tools/darwin-lld)

# macOS debug info. The Debug modes ask for DWARF 3, but FPC 3.2.x's DWARF 3
# writer has no case for Objective-C classes and stops with "Internal error
# 200609171" on the first unit using CocoaAll types; its DWARF 2 writer handles
# them. -gw2 comes after the mode's -gw3 on the command line, so it wins.
# Evaluated when used, since debug targets set BUILD_MODE per target.
DARWIN_DEBUG_FLAGS = $(if $(and $(filter Darwin,$(UNAME_S)),$(filter Debug,$(BUILD_MODE))),--opt=-gw2)

# macOS development bundle identity. Trndi keeps its settings in NSUserDefaults
# under the bundle identifier, so the .app in $(OUTDIR) gets its own id and name
# to keep a development build from sharing settings (and a Dock/Spotlight name)
# with an installed Trndi (com.slicke.Trndi). Only $(OUTDIR) is touched; the
# dist/macos*.sh packaging scripts write their own Info.plist.
#
# The bundle also gets DEV_BUNDLE_ICON as its icon so it is easy to tell apart
# from an installed Trndi in the Dock.
#
# Set DEV_BUNDLE_ID= (empty) to keep the Info.plist Lazarus generated.
ifeq ($(UNAME_S),Darwin)
  DEV_BUNDLE_ID ?= com.slicke.Trndi.dev
  DEV_BUNDLE_NAME ?= Trndi Dev
  DEV_BUNDLE_ICON ?= Trndi-macos-dev.png
endif
MARK_DEV_BUNDLE = p="$(OUTDIR)/$(basename $(LPI)).app/Contents/Info.plist"; \
  if [ -n "$(DEV_BUNDLE_ID)" ] && [ -f "$$p" ]; then \
    plutil -replace CFBundleIdentifier -string "$(DEV_BUNDLE_ID)" "$$p" && \
    plutil -replace CFBundleName -string "$(DEV_BUNDLE_NAME)" "$$p" && \
    plutil -replace CFBundleDisplayName -string "$(DEV_BUNDLE_NAME)" "$$p" && \
    echo "Marked $(OUTDIR)/$(basename $(LPI)).app as $(DEV_BUNDLE_ID)"; \
    if [ -f "$(DEV_BUNDLE_ICON)" ]; then \
      res="$(OUTDIR)/$(basename $(LPI)).app/Contents/Resources"; set="$(OUTDIR)/Trndi.iconset"; \
      rm -rf "$$set" && mkdir -p "$$set" "$$res" && \
      for s in 16 32 128 256 512; do \
        sips -z $$s $$s "$(DEV_BUNDLE_ICON)" --out "$$set/icon_$${s}x$${s}.png" >/dev/null && \
        sips -z $$((s*2)) $$((s*2)) "$(DEV_BUNDLE_ICON)" --out "$$set/icon_$${s}x$${s}@2x.png" >/dev/null \
          || exit 1; \
      done && \
      iconutil -c icns "$$set" -o "$$res/Trndi.icns" && rm -rf "$$set" && \
      plutil -replace CFBundleIconFile -string "Trndi.icns" "$$p" && \
      touch "$(OUTDIR)/$(basename $(LPI)).app" && \
      echo "Set $(DEV_BUNDLE_ICON) as icon for $(OUTDIR)/$(basename $(LPI)).app"; \
    fi; \
  fi

LAZBUILD_FLAGS = --widgetset=$(WIDGETSET) --build-mode="$(BUILD_MODE_NAME)" $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) $(DARWIN_DEBUG_FLAGS)

# Determine a build-mode suitable for 'noext' (prefer Qt6 No Extensions or No Ext)
NOEXT_BUILD_MODE_NAME = No Ext ($(BUILD_MODE))

NOEXT_LAZBUILD_FLAGS = --widgetset=$(WIDGETSET) --build-mode="$(NOEXT_BUILD_MODE_NAME)" $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) $(DARWIN_DEBUG_FLAGS)

.PHONY: all help check build release debug test test-noserver noext-test noext-test-noserver clean distclean dist install uninstall run run-single run-debug list-modes list-modules check-module-names assets check-assets dashboard check-dashboard ide-libs shim ptop lang-check

all: release

help:
	@echo "Trndi Makefile"
	@echo "  make [target]"
	@echo "Targets:"
	@echo "  release    Build release (default)"
	@echo "  debug      Build debug"
	@echo "  build      Generic build (honors BUILD_MODE and WIDGETSET)"
	@echo "  run        Build, then run Trndi from $(OUTDIR) (macOS: opens the .app bundle; RUN_ARGS forwards arguments)"
	@echo "  run-single Like run, but starts Trndi with --no-multi (skips the account picker)"
	@echo "  run-debug  Like run, but on a debug build (RUN_ARGS=--no-multi skips the account picker)"
	@echo "  test       Build and run tests (runner spawns an in-process Pascal test server)"
	@echo "  test-noserver  Run console tests, skipping the embedded test server (TRNDI_NO_TESTSERVER=1)"
	@echo "  noext-test  Build and run tests without extension support"
	@echo "  noext-test-noserver  Run console tests without extension support, skipping the test server (TRNDI_NO_TESTSERVER=1)"
	@echo "  list-modes Show available project build modes from $(LPI)"
	@echo "  list-modules Show Pascal 'unit' modules found under units/"
	@echo "  check-module-names Check for mismatches between filenames and 'unit' declarations (uses scripts/check-module-names.pl)"
	@echo "  show-mode  Show resolved build-mode and lazbuild flags"
	@echo "  ide-libs   Copy the QuickJS engine + ABI shim into the project root, so Extensions builds run from the Lazarus IDE (F9) find them"
	@echo "  shim       Build the QuickJS ABI shim for this host against an engine that is already installed (see externals/quickjs/build.sh for the engine itself)"
	@echo "  noext      Build without JavaScript extension support (no QuickJS libraries needed) - use noext-release/noext-debug to override mode"
	@echo "  assets     Regenerate compiled-in resource bundles (.lrs), e.g. the CareLink login helper (needs lazres)"
	@echo "  check-assets  Fail if a committed .lrs is out of sync with its sources (CI guard)"
	@echo "  dashboard  Regenerate $(DASHBOARD_INC) (the web API's embedded dashboard page) from $(DASHBOARD_HTML)"
	@echo "  check-dashboard  Fail if $(DASHBOARD_INC) is out of sync with $(DASHBOARD_HTML) (CI guard)"
	@echo "  ptop       Regenerate $(PTOP_CFG) from $(JCF_SETTINGS) (formatter config for ptop)"
	@echo "  lang-check Audit lang/: list resource strings missing from $(POT) and validate every .po (read-only; needs gettext for the .po half)"
	@echo "  clean      Remove common build artifacts (*.o, *.ppu, *.compiled, executables)"
	@echo "  distclean  clean, plus the rest of the ignored residue: built binaries, link*.res, heaptrc/log output, $(OUTDIR)/, lib/, backup/ dirs, versioned QuickJS sonames"
	@echo "  dist       Create a minimal tarball in $(OUTDIR)"
	@echo "  install    Install binary plus (on Linux/BSD) desktop entry, icon and AppStream metadata to PREFIX (default /usr/local; requires sudo)"
	@echo "  uninstall  Remove everything 'make install' put under PREFIX (requires sudo)"
	@echo "Variables:" 
	@echo "  LAZBUILD (default: lazbuild on PATH, else /Applications/lazarus/lazbuild (macOS) or ~/fpcupdeluxe/lazarus/lazbuild; currently $(LAZBUILD))"
	@echo "  WIDGETSET (default: $(WIDGETSET))"
	@echo "  BUILD_MODE (default: $(BUILD_MODE))"
	@echo "  CPU_FLAG (default: empty). --cpu=<name> is passed to lazbuild and also picks the prebuilt QuickJS directory (otherwise the host CPU does)."
	@echo "  LIBGCC_DIR (Linux; default: asked of gcc, currently '$(LIBGCC_DIR)'). Set empty to opt out."
	@echo "  LD64_LLD (macOS; default: ld64.lld if installed, currently '$(LD64_LLD)'). Links through LLVM lld instead of Apple ld. Set empty to opt out."
	@echo "  DEV_BUNDLE_ID / DEV_BUNDLE_NAME (macOS; default: com.slicke.Trndi.dev / Trndi Dev). Identity of the .app in $(OUTDIR), so a dev build keeps its own settings. Set DEV_BUNDLE_ID empty to opt out."
	@echo "  DEV_BUNDLE_ICON (macOS; default: Trndi-macos-dev.png). Icon for the .app in $(OUTDIR)."

check:
ifeq ($(OS),Windows_NT)
	@if exist "$(subst /,\,$(LAZBUILD))" (echo "Using $(LAZBUILD)") else (echo "lazbuild not found; please install Lazarus build tools (lazarus_bin) or set LAZBUILD" & exit 1)
else
	@command -v $(LAZBUILD) >/dev/null 2>&1 || (echo "lazbuild not found; please install Lazarus build tools (lazarus_bin) or set LAZBUILD" && exit 1)
	@echo "Using $(LAZBUILD)"
endif
.PHONY: qjs-links
qjs-links:
	@# -lqjs resolves through the unversioned libqjs.so symlink, which is not in
	@# git (checkouts onto NTFS flatten symlinks into empty files), so recreate it
	@# in the library search directory before lazbuild links. macOS needs nothing
	@# here: build.sh ships a single unversioned libqjs.dylib for that reason.
	@real=$$(cd "$(QJS_DIR)" 2>/dev/null && ls libqjs.so.[0-9]*.[0-9]*.[0-9]* 2>/dev/null | head -1); \
	if [ -n "$$real" ]; then \
	  ( cd "$(QJS_DIR)" && ln -sf "$$real" libqjs.so.0 && ln -sf libqjs.so.0 libqjs.so ); \
	fi

# Build the QuickJS ABI shim (externals/quickjs/tq_shim.c) for this host. The
# engine is not rebuilt: this links against whichever libqjs is already in
# $(QJS_DIR), or the system one where the platform packages quickjs-ng (Haiku:
# pkgman install quickjs_ng quickjs_ng_devel). The shim is Trndi's own code, so
# it is the half that has to be compiled on any target prebuilt/ has no binary
# for. To build the engine as well, use externals/quickjs/build.sh <target>.
.PHONY: shim
shim:
	@externals/quickjs/build.sh shim

# Stage the QuickJS libraries in the project root. The Lazarus IDE builds and
# runs Trndi there, not in $(OUTDIR), so an Extensions build started with F9
# otherwise fails to load the engine. Independent of build mode: run it once per
# checkout (and again after refreshing externals/quickjs/prebuilt). The libraries
# are gitignored in the root; 'make clean' removes them.
.PHONY: ide-libs
ide-libs: qjs-links
	$(call stage-qjs-libs,. $(if $(QJS_LIBSUBDIR),./$(QJS_LIBSUBDIR)))

build: qjs-links
	mkdir -p $(OUTDIR)
	@echo "Building $(LPI) (mode=$(BUILD_MODE_NAME), widgetset=$(WIDGETSET)) -> $(OUTDIR)"
	@# Note: avoid passing -B <outdir> to lazbuild — some lazbuild versions misinterpret it as a package name.
	@$(LAZBUILD) $(LAZBUILD_FLAGS) $(LPI)
	@echo "Build finished. Artifacts are in $(OUTDIR)"
	@# Ensure that if lazbuild produced the executable in the project dir we copy it into $(OUTDIR) (overwrite if present)
	@# Remove the old executables first: cp rewrites a file in place, and macOS keeps
	@# the code signature it checked for that inode, so a rewritten binary that has
	@# run before can be killed at launch ("Launch failed", error 162).
	@for f in "$(basename $(LPI))" "$(basename $(LPI)).exe" "$(basename $(LPI)).app"; do \
	  if [ -e "$$f" ]; then rm -f "$(OUTDIR)/$(basename $(LPI)).app/Contents/MacOS/$(basename $(LPI))"; [ -d "$$f" ] || rm -f "$(OUTDIR)/$$f"; cp -r "$$f" "$(OUTDIR)/" && echo "Copied $$f to $(OUTDIR)"; fi; \
	done;
	@$(MARK_DEV_BUNDLE)
	@if [ -f "$(OUTDIR)/$(basename $(LPI))" ] || [ -f "$(OUTDIR)/$(basename $(LPI)).exe" ] || [ -d "$(OUTDIR)/$(basename $(LPI)).app" ]; then \
	  echo "Found in $(OUTDIR)"; \
	else \
	  echo "Warning: no executable found in project dir or $(OUTDIR)"; \
	fi; \
	# Copy translations into build dir for packaging/runtime
	if [ -d "lang" ]; then mkdir -p "$(OUTDIR)/lang" && cp -r lang/. "$(OUTDIR)/lang/" && echo "Copied translations to $(OUTDIR)/lang"; fi
	@# The extension engine links quickjs-ng and its ABI shim as shared libraries,
	@# which must sit beside the executable (QJS_BUILD_DESTS is empty, and this
	@# expands to nothing, for No Ext builds — they never load them).
	$(if $(QJS_BUILD_DESTS),$(call stage-qjs-libs,$(QJS_BUILD_DESTS)))
	@# Strip embedded debug info for smaller Release binaries (Linux default; override STRIP_RELEASE=0)
	@if [ "$(BUILD_MODE)" = "Release" ] && [ "$(STRIP_RELEASE)" = "1" ]; then \
	  if [ -f "$(OUTDIR)/Trndi" ]; then \
	    if command -v "$(STRIP)" >/dev/null 2>&1; then \
	      echo "Stripping $(OUTDIR)/Trndi"; \
	      "$(STRIP)" --strip-unneeded "$(OUTDIR)/Trndi" 2>/dev/null || "$(STRIP)" "$(OUTDIR)/Trndi" || true; \
	    else \
	      echo "strip not found; skipping strip step"; \
	    fi; \
	  fi; \
	fi

release: BUILD_MODE := Release
release: build

debug: BUILD_MODE := Debug
debug: build

# The test builds use --build-all, not -B: FPC trunk's TCustomApplication
# fixes option case sensitivity by the last option on the command line, so a
# trailing short -B makes lazbuild ignore every long option before it
# (--widgetset, --cpu, and the --pcp from fpcupdeluxe's lazarus.cfg).
test: check qjs-links
	@echo "Building console tests (tests/TrndiTestConsole.lpi)"
	@$(LAZBUILD) --widgetset=$(WIDGETSET) $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) --build-all tests/TrndiTestConsole.lpi
	@# ext_js_tests links the QuickJS engine and its ABI shim; the test binary
	@# carries a runpath relative to itself, so put them beside it.
	$(call stage-qjs-libs,$(QJS_TEST_DESTS))
	@echo "Running console tests (embedded Pascal test server)"
	@./tests/TrndiTestConsole

noext-test: qjs-links
	@echo "Building console tests (tests/TrndiTestConsole.lpi) without extension support"
	@$(LAZBUILD) --widgetset=$(WIDGETSET) $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) --build-all tests/TrndiTestConsole.lpi
	@# ext_js_tests links the QuickJS engine and its ABI shim; the test binary
	@# carries a runpath relative to itself, so put them beside it.
	$(call stage-qjs-libs,$(QJS_TEST_DESTS))
	@echo "Running console tests (embedded Pascal test server)"
	@./tests/TrndiTestConsole

test-noserver: check qjs-links
	@echo "Building console tests (tests/TrndiTestConsole.lpi)"
	@$(LAZBUILD) --widgetset=$(WIDGETSET) $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) --build-all tests/TrndiTestConsole.lpi
	@# ext_js_tests links the QuickJS engine and its ABI shim; the test binary
	@# carries a runpath relative to itself, so put them beside it.
	$(call stage-qjs-libs,$(QJS_TEST_DESTS))
	@echo "Running tests without embedded test server (TRNDI_NO_TESTSERVER=1)"
	@TRNDI_NO_TESTSERVER=1 ./tests/TrndiTestConsole

noext-test-noserver: qjs-links
	@echo "Building console tests (tests/TrndiTestConsole.lpi) without extension support"
	@$(LAZBUILD) --widgetset=$(WIDGETSET) $(CPU_FLAG) $(LIBGCC_FLAGS) $(DARWIN_LD_FLAGS) --build-all tests/TrndiTestConsole.lpi
	@# ext_js_tests links the QuickJS engine and its ABI shim; the test binary
	@# carries a runpath relative to itself, so put them beside it.
	$(call stage-qjs-libs,$(QJS_TEST_DESTS))
	@echo "Running tests without embedded test server (TRNDI_NO_TESTSERVER=1)"
	@TRNDI_NO_TESTSERVER=1 ./tests/TrndiTestConsole

# Regenerate compiled-in resource bundles (.lrs) from their source files, e.g.
# the CareLink login helper. Run after editing tools/carelink-login/* and commit
# the updated .lrs. Mirrors 'make.ps1 assets' on Windows.
assets:
	@if [ -z "$(LAZRES)" ]; then echo "lazres not found; set LAZRES=/path/to/lazres (it ships with Lazarus, e.g. /usr/lib/lazarus/<ver>/tools/lazres)"; exit 1; fi
	@echo "Regenerating $(CARELINK_ASSET_LRS) via $(LAZRES)"
	@$(LAZRES) $(CARELINK_ASSET_LRS) $(CARELINK_ASSET_SRCS)

# Fail if a committed .lrs is out of sync with its source files (CI guard). The
# resource content is keyed off the source file names, not the output path, so a
# temp regeneration diffs cleanly against the committed copy.
check-assets:
	@if [ -z "$(LAZRES)" ]; then echo "lazres not found; cannot verify $(CARELINK_ASSET_LRS) is current. Set LAZRES=/path/to/lazres."; exit 1; fi
	@tmp=$$(mktemp); \
	 $(LAZRES) $$tmp $(CARELINK_ASSET_SRCS) >/dev/null; \
	 if ! diff --strip-trailing-cr -q "$$tmp" "$(CARELINK_ASSET_LRS)" >/dev/null 2>&1; then \
	   rm -f "$$tmp"; \
	   echo "ERROR: $(CARELINK_ASSET_LRS) is stale — run 'make assets' and commit the result."; \
	   exit 1; \
	 fi; \
	 rm -f "$$tmp"; \
	 echo "$(CARELINK_ASSET_LRS) is up to date."

# Regenerate the embedded dashboard include from its HTML source. Plain awk, so
# it runs everywhere the Makefile does; 'make.ps1 dashboard' is the Windows twin.
dashboard:
	@echo "Regenerating $(DASHBOARD_INC) from $(DASHBOARD_HTML)"
	@awk -f $(DASHBOARD_GEN) $(DASHBOARD_HTML) > $(DASHBOARD_INC)

# Fail if the committed include no longer matches the HTML (CI guard).
check-dashboard:
	@tmp=$$(mktemp); \
	 awk -f $(DASHBOARD_GEN) $(DASHBOARD_HTML) > $$tmp; \
	 if ! diff --strip-trailing-cr -q "$$tmp" "$(DASHBOARD_INC)" >/dev/null 2>&1; then \
	   rm -f "$$tmp"; \
	   echo "ERROR: $(DASHBOARD_INC) is stale — run 'make dashboard' and commit the result."; \
	   exit 1; \
	 fi; \
	 rm -f "$$tmp"; \
	 echo "$(DASHBOARD_INC) is up to date."

# Regenerate the ptop formatter config from JCFSettings.xml, keeping the JEDI
# Code Formatter profile the only place formatting is described. ptop maps just
# a subset of it; the generated header lists what was and was not carried over.
# Mirrors '.\make.ps1 ptop' on Windows.
ptop:
	@perl scripts/jcf-to-ptop.pl -o $(PTOP_CFG)
	@echo "Wrote $(PTOP_CFG). Indent and line length are ptop command-line options, not"
	@echo "config keys, so run it as: ptop $$(perl scripts/jcf-to-ptop.pl --args) -c $(PTOP_CFG) <in> <out>"

# Audit the translation catalogs: report resource strings that never reached
# $(POT), then validate every .po. Read-only by design.
#
# There is deliberately no target that *writes* lang/. Lazarus' updatepofiles
# rebuilds the .pot as exactly the union of the resource files handed to it and
# prunes everything else — from the .pot and from every .po. The .rsj set a
# checkout has depends on which platform and which build mode last ran, so
# generating from a local build would silently delete other platforms' strings
# (a Linux-only build here lacks trndi.native.win and trndi.api.librelinkup).
# doc/LANGUAGES.md has the manual recipe and the file list it needs.
lang-check:
	@set -e; \
	tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	{ find lib -name '*.rsj' 2>/dev/null; find units/forms -name '*.lrj' 2>/dev/null; } \
	  | xargs -r grep -ho '"name":"[^"]*","sourcebytes":\[[^]]*\],"value":"[^"]*"' 2>/dev/null \
	  | sed 's/"name":"//; s/","sourcebytes":\[[^]]*\],"value":"/\t/; s/"$$//' \
	  | sort -u > "$$tmp/pairs"; \
	cut -f1 "$$tmp/pairs" | sort -u > "$$tmp/have"; \
	sed -n 's/^#: //p' $(POT) | sort -u > "$$tmp/pot"; \
	if [ ! -s "$$tmp/have" ]; then \
	  echo "No .rsj/.lrj found — build first ('make'), or the audit has nothing to compare."; \
	  exit 0; \
	fi; \
	echo "Resource strings in this checkout: $$(wc -l < "$$tmp/have")   entries in $(POT): $$(wc -l < "$$tmp/pot")"; \
	grep -Fxv -f "$$tmp/pot" "$$tmp/have" > "$$tmp/miss" || true; \
	awk -F'\t' 'NR==FNR{m[$$0];next} $$1 in m' "$$tmp/miss" "$$tmp/pairs" > "$$tmp/mp"; \
	echo; \
	awk -F'\t' -v all="$(LANG_ALL)" ' \
	  { \
	    n = split($$1, p, "."); comp = (n >= 2) ? p[n-1] : ""; \
	    ph = ($$2 == "?") || ($$2 == "Trndi") \
	      || ($$2 ~ /^[0-9]+%?$$/) \
	      || ($$2 ~ /^[[:punct:]]+$$/) \
	      || ($$2 ~ /^(\\u[0-9A-Fa-f][0-9A-Fa-f][0-9A-Fa-f][0-9A-Fa-f])+$$/) \
	      || (tolower($$2) == comp); \
	    if (ph && all == "") { skipped++; next } \
	    if (!shown++) print "Missing from $(POT) — untranslatable until added:"; \
	    printf "  %-44s = \"%s\"\n", $$1, $$2; \
	  } \
	  END { \
	    if (!shown) print "All resource strings built here are present in $(POT)."; \
	    if (skipped) printf "\n(%d design-time placeholders skipped: \"?\" help buttons, unedited\n component names, numeric mock-ups. LANG_ALL=1 lists them. The real fix is\n Localized=False on those properties in the Lazarus object inspector.)\n", skipped; \
	  } \
	' "$$tmp/mp"; \
	echo; \
	if ! command -v $(MSGFMT) >/dev/null 2>&1; then \
	  echo "$(MSGFMT) not found — skipping .po validation (install gettext to enable)."; \
	  exit 0; \
	fi; \
	rc=0; \
	for po in lang/Trndi.*.po; do \
	  [ -e "$$po" ] || continue; \
	  printf '%-22s ' "$$(basename "$$po")"; \
	  $(MSGFMT) --check-format --check-header --statistics -o /dev/null "$$po" || rc=1; \
	done; \
	exit $$rc

list-modes:
	@echo "Available build modes in $(LPI):"
	@perl -0777 -ne 'while (/<Item\s+Name\s*=\s*"([^"]+)"/g) { print "  - $$1\n" }' $(LPI) || true

list-modules:
	@echo "Modules (units) found under units/ (grouped by dot-separated names):"
	@find units -type f \( -name '*.pp' -o -name '*.pas' \) -print0 | xargs -0 -n1 perl -nle 'if (/^\s*unit\s+([A-Za-z0-9_.]+)/) { print "$$1\t$$ARGV"; close(ARGV) }' | sort -u | perl scripts/list-modules-tree.pl || echo "  (no modules found)"

check-module-names:
	@echo "Checking unit declarations vs filenames..."
	@find units -type f \( -name '*.pp' -o -name '*.pas' \) -print0 | xargs -0 -n1 scripts/check-module-names.pl || (echo "\nOne or more mismatches found; run 'make check-module-names' to show them" && exit 1)

show-mode:
	@echo "Resolved build mode: $(BUILD_MODE_NAME)"
	@echo lazbuild flags: $(LAZBUILD_FLAGS)
	@echo "(WIDGETSET=$(WIDGETSET), BUILD_MODE=$(BUILD_MODE))"
	@echo "QuickJS libraries: $(QJS_DIR)"

# Run the built binary (build first). Use RUN_ARGS to forward arguments to the program.
# On macOS the app bundle is launched through LaunchServices (open), so it runs
# with its bundle identity, Dock icon and activation like a Finder launch; the
# bare $(OUTDIR)/Trndi the build also leaves there is not used. -n starts a new
# instance even if Trndi is already running (otherwise open just activates the
# old build), -W waits for it to quit, and --stdout/--stderr keep its output in
# this terminal. Without a terminal (CI, editor tasks) the bundle's executable
# is run directly instead.
run: build
	@echo "Running Trndi from $(OUTDIR)"
	@set -e; \
	app="$(abspath $(OUTDIR))/Trndi.app"; \
	if [ "$(UNAME_S)" = "Darwin" ] && [ -x "$$app/Contents/MacOS/Trndi" ]; then \
	  if tty=$$(tty 2>/dev/null); then open -n -W --stdout "$$tty" --stderr "$$tty" "$$app" --args $(RUN_ARGS); \
	  else "$$app/Contents/MacOS/Trndi" $(RUN_ARGS); fi; \
	elif [ -x "$(OUTDIR)/Trndi" ]; then "$(OUTDIR)/Trndi" $(RUN_ARGS); \
	elif [ -x "$(OUTDIR)/Trndi.app/Contents/MacOS/Trndi" ]; then "$(OUTDIR)/Trndi.app/Contents/MacOS/Trndi" $(RUN_ARGS); \
	elif [ -f "$(OUTDIR)/Trndi.exe" ]; then "$(OUTDIR)/Trndi.exe" $(RUN_ARGS); \
	elif [ -x "./Trndi" ]; then ./Trndi $(RUN_ARGS); \
	elif [ -f "./Trndi.exe" ]; then ./Trndi.exe $(RUN_ARGS); \
	else echo "Executable not found in $(OUTDIR) or project dir; build first"; exit 1; fi

# run, started with --no-multi: skips the account picker Trndi opens at start-up
# when several accounts are configured, so the app comes straight up on the
# default account (manual checks, screenshots). RUN_ARGS still adds to it.
run-single: override RUN_ARGS += --no-multi
run-single: run

# run on a debug build. The mode reaches build through run, so this is the same
# as 'make run BUILD_MODE=Debug'.
run-debug: BUILD_MODE := Debug
run-debug: run

# Build without JavaScript extension support. The "No Ext" build modes compile
# without TrndiExt, so nothing links QuickJS and no shared libraries are needed.
noext:
	@echo "Building without extensions (mode=$(NOEXT_BUILD_MODE_NAME), widgetset=$(WIDGETSET))"
	@set -e; \
	 $(LAZBUILD) $(NOEXT_LAZBUILD_FLAGS) $(LPI); \
	 { \
	  echo "Build complete (without extensions). Copying artifacts to $(OUTDIR)"; \
	  mkdir -p $(OUTDIR); \
	  for f in "$(basename $(LPI))" "$(basename $(LPI)).exe" "$(basename $(LPI)).app"; do \
	    if [ -e "$$f" ]; then rm -f "$(OUTDIR)/$(basename $(LPI)).app/Contents/MacOS/$(basename $(LPI))"; [ -d "$$f" ] || rm -f "$(OUTDIR)/$$f"; cp -r "$$f" "$(OUTDIR)/" && echo "Copied $$f to $(OUTDIR)"; fi; \
	  done; \
	  if [ -f "$(OUTDIR)/$(basename $(LPI))" ] || [ -f "$(OUTDIR)/$(basename $(LPI)).exe" ] || [ -d "$(OUTDIR)/$(basename $(LPI)).app" ]; then \
	    echo "Found in $(OUTDIR)"; \
	  else \
	    echo "Warning: no executable found in project dir or $(OUTDIR)"; \
	  fi; \
	  if [ -d "lang" ]; then mkdir -p "$(OUTDIR)/lang" && cp -r lang/. "$(OUTDIR)/lang/" && echo "Copied translations to $(OUTDIR)/lang"; fi; \
	  $(MARK_DEV_BUNDLE); \
	  if [ "$(BUILD_MODE)" = "Release" ] && [ "$(STRIP_RELEASE)" = "1" ]; then \
	    if [ -f "$(OUTDIR)/Trndi" ]; then \
	      if command -v "$(STRIP)" >/dev/null 2>&1; then \
	        echo "Stripping $(OUTDIR)/Trndi"; \
	        "$(STRIP)" --strip-unneeded "$(OUTDIR)/Trndi" 2>/dev/null || "$(STRIP)" "$(OUTDIR)/Trndi" || true; \
	      fi; \
	    fi; \
	  fi; \
	 }

noext-release: BUILD_MODE := Release
noext-release: noext

noext-debug: BUILD_MODE := Debug
noext-debug: noext

clean:
	@echo "Cleaning common products..."
	@find . -maxdepth 3 \( \
	  \( -type f \( -name '*.o' -o -name '*.ppu' -o -name '*.compiled' -o -name '*.a' -o -name '*.so' -o -name '*.dll' -o -name '*.exe' -o -name '*.app' -o -name '$(LPI).noext-*' -o -name '*.noext-*.lpi' -o -name '*.noext-*.res' -o -name '*.noext-*.ico' -o -name '*.noext-*.png' \) \) \
	  -o \( -type d -name '*.app' \) \
	\) -print0 | xargs -0 -r rm -rf || true
	@echo "(Note: Lazarus project files and sources are not removed, but temporary noext project files (e.g. $(LPI).noext-*) are cleaned.)"

# Everything 'clean' removes, plus the ignored residue a working tree collects
# over time: the built binaries, linker response files (link*.res), heaptrc and
# log output, the staging dir, unit output dirs, Lazarus backup dirs and the
# versioned QuickJS sonames the build copies next to the executables. Sources,
# project files, assets/ and the committed prebuilt libraries under externals/
# are never touched. Mirrors what .gitignore lists; keep the two in step.
distclean: clean
	@echo "Removing remaining build residue..."
	@[ -n "$(OUTDIR)" ] && rm -rf "$(OUTDIR)" || true
	@rm -rf lib tests/lib
	@find . \( -path ./.git -o -path ./externals \) -prune -o -type d -name backup -print0 | xargs -0 -r rm -rf
	@rm -f Trndi Trndi-arm64 Trndi-arm Trndi-amd64 Trndi-linux tests/TrndiTest tests/TrndiTestConsole
	@rm -f Trndi.res link*.res tests/link*.res *.trc tests/*.trc trndi.log trndi.log.locked tests/*.log tests/*.pid tests/*.out
	@rm -f *.so.[0-9]* tests/*.so.[0-9]* *.lps *.tmp
	@find . \( -path ./.git -o -path ./externals -o -path ./assets \) -prune -o -type f \( -name '*.dbg' -o -name '*.or' -o -name '*.rsj' -o -name '*.rst' -o -name '*.lrt' -o -name '*.lrs' \) -print0 | xargs -0 -r rm -f
	@echo "(Note: run 'make ide-libs' or a build to restore the QuickJS libraries next to the executable.)"

dist: build
	@mkdir -p $(OUTDIR)
	@TSTAMP=$$(date +%Y%m%d%H%M%S); echo "Creating $(OUTDIR)/trndi-$${TSTAMP}.tar.gz"; tar czf "$(OUTDIR)/trndi-$${TSTAMP}.tar.gz" README.md Trndi.lpi || true

PREFIX ?= /usr/local

install: build
	@echo "Installing to $(PREFIX) (requires sudo)"
	@set -e; \
	NAME="$(basename $(LPI))"; \
	SRC=""; \
	if [ -x "$(OUTDIR)/$$NAME" ]; then SRC="$(OUTDIR)/$$NAME"; \
	elif [ -x "$(OUTDIR)/$$NAME.app/Contents/MacOS/$$NAME" ]; then SRC="$(OUTDIR)/$$NAME.app/Contents/MacOS/$$NAME"; \
	elif [ -f "$(OUTDIR)/$$NAME.exe" ]; then SRC="$(OUTDIR)/$$NAME.exe"; \
	elif [ -x "./$$NAME" ]; then SRC="./$$NAME"; \
	elif [ -f "./$$NAME.exe" ]; then SRC="./$$NAME.exe"; \
	else echo "Binary not found. Run 'make release' and ensure lazbuild produced an executable in the project dir."; exit 1; fi; \
	sudo install -m 755 "$$SRC" "$(PREFIX)/bin/"; \
	case "$$(uname -s)" in \
	Linux|*BSD|DragonFly) \
	  echo "Installing desktop entry, icon and AppStream metadata..."; \
	  sudo install -d -m 755 "$(PREFIX)/share/applications" "$(PREFIX)/share/metainfo" "$(PREFIX)/share/icons/hicolor/256x256/apps"; \
	  sudo install -m 644 dist/linux/trndi.desktop "$(PREFIX)/share/applications/trndi.desktop"; \
	  sudo install -m 644 dist/linux/com.slicke.trndi.metainfo.xml "$(PREFIX)/share/metainfo/"; \
	  TMPDIR_ICON=$$(mktemp -d); \
	  if command -v magick >/dev/null 2>&1; then magick Trndi.png -resize 256x256 "$$TMPDIR_ICON/trndi.png"; \
	  elif command -v convert >/dev/null 2>&1; then convert Trndi.png -resize 256x256 "$$TMPDIR_ICON/trndi.png"; \
	  else cp Trndi.png "$$TMPDIR_ICON/trndi.png"; fi; \
	  sudo install -m 644 "$$TMPDIR_ICON/trndi.png" "$(PREFIX)/share/icons/hicolor/256x256/apps/trndi.png"; \
	  rm -rf "$$TMPDIR_ICON"; \
	  if command -v gtk-update-icon-cache >/dev/null 2>&1; then sudo gtk-update-icon-cache -q "$(PREFIX)/share/icons/hicolor" || true; fi; \
	  if command -v update-desktop-database >/dev/null 2>&1; then sudo update-desktop-database -q "$(PREFIX)/share/applications" || true; fi; \
	  echo "Optional panel indicators: ./gnome-shell-extension/install.sh or ./kde-plasmoid/install.sh"; \
	  ;; \
	esac

uninstall:
	@echo "Removing Trndi from $(PREFIX) (requires sudo)"
	@set -e; \
	NAME="$(basename $(LPI))"; \
	sudo rm -f "$(PREFIX)/bin/$$NAME"; \
	sudo rm -f "$(PREFIX)/share/applications/trndi.desktop"; \
	sudo rm -f "$(PREFIX)/share/metainfo/com.slicke.trndi.metainfo.xml"; \
	sudo rm -f "$(PREFIX)/share/icons/hicolor/256x256/apps/trndi.png"; \
	if command -v gtk-update-icon-cache >/dev/null 2>&1; then sudo gtk-update-icon-cache -q "$(PREFIX)/share/icons/hicolor" || true; fi; \
	if command -v update-desktop-database >/dev/null 2>&1; then sudo update-desktop-database -q "$(PREFIX)/share/applications" || true; fi

ifndef MAKEFILE_MAIN
$(error Use toplevel Makefile, please.)
else

# test-matrix
.PHONY: test-matrix

test-matrix: BACKEND_URL?=http://127.0.0.1:8008/ol/test-matrix3
test-matrix:
	BACKEND_URL=$(BACKEND_URL) SESSION=$(shell curl -s -X POST "$(BACKEND_URL)?build=$(VERSION)" 2>/dev/null) \
	$(MAKE) -s check

# ############################################################
# -- main testing primitives --------------
.PHONY: check # run all tests and platforms
.PHONY: check-native # only native platform

# regression tests only
.PHONY: regression-tests
.PHONY: regression-tests-native

regression-tests-native:
	DEV_MODE=0 $(MAKE) regression-tests

# -----------------------------------------
# enable as first part of global testing
check: clean-log
clean-log:
	rm -f tmp/check.log

check: regression-tests

# -----------------------------
# notifications:
ok:="$(green) ✓ $(done)"
fail:="$(red) ✗ $(done)"

MACHINE ?= $(shell uname -m)

# set to 0 to disable platforms automatic detection
HAVE_PLATFORM ?= 1

# try to maximize testings under main development platform
# TODO?: change to MULTIPLATFORM_MODE ?= 1
ifeq ($(UNAME)-$(MACHINE),Linux-x86_64)
DEV_MODE ?= 1
endif
DEV_MODE ?= 0

# note: use 2>/dev/null in "shell command" to avoid
#       make call optimization and really run shell.


# ================================================================
BOOTLIN ?= /opt/Bootlin/

# $1 = arch key (AARCH64 | ARMV5 | MIPS | X86_32 | ...)
# $2 = libc real name (glibc | musl | uclibc)
# $3 = bootlin folder (mips32-glibc, mips-glibc, armv7-musl, ...)
# $4 = gcc toolset (mips-buildroot-linux-gnu, ...)
# $5 = qemu binary (qemu-mips, qemu-mipsel, qemu-arm, ...)
define arch-libc-template
TOOLCHAIN_$(1)_$(2) ?= $(BOOTLIN)/$(3)
CC_$(1)_$(2)        ?= $$(TOOLCHAIN_$(1)_$(2))/bin/$(4)-gcc
SYSROOT_$(1)_$(2)   ?= $$(TOOLCHAIN_$(1)_$(2))/$(4)/sysroot
QEMU_$(1)_$(2)      ?= $(5) -L $$(SYSROOT_$(1)_$(2))
CFLAGS_$(1)_$(2)    ?= $(6)

ifneq ($$(wildcard $$(CC_$(1)_$(2))),)
ifneq ($$(if $$(strip $(5)),$$(shell command -v $(5) 2>/dev/null),1),)
HAVE_$(1)_$(2) ?= $$(if $$(HAVE_$(1)),$$(HAVE_$(1)),$$(HAVE_PLATFORM))
endif
endif
HAVE_$(1)_$(2) ?= 0
# $$(info HAVE_$(1)_$(2) = $$(HAVE_$(1)_$(2)))

tmp/%-$(3)-debug: CC=$$(CC_$(1)_$(2))
tmp/%-$(3)-debug: $$(TEST_DEPS)
	$$(call build-olvm,$$@,$$(TEST_CFLAGS_DEBUG) $$(CFLAGS_$(1)_$(2)) $$(OLVM_EXPORT))

tmp/%-$(3)-release: CC=$$(CC_$(1)_$(2))
tmp/%-$(3)-release: $$(TEST_DEPS)
	$$(call build-olvm,$$@,$$(TEST_CFLAGS_RELEASE) $$(CFLAGS_$(1)_$(2)) $$(OLVM_EXPORT))

ifeq ($$(DEV_MODE)$$(HAVE_$(1)_$(2)),11)
olvm-binaries: $$(if $$(filter 1,$$(DEV_MODE))$$(filter 1,$$(HAVE_$(1))),tmp/olvm-$(3)-debug tmp/olvm-$(3)-release)
endif


# subheader and columns
test-matrix-subheader-$(1): test-matrix-subheader-$(1)-$(2)
test-matrix-subheader-$(1)-$(2):
	@if [ "$$(DEV_MODE)$$(HAVE_$(1)_$(2))" = "11" ]; then \
	    printf '| %-6s' $(2); \
	fi

test-matrix-columns-$(1): test-matrix-columns-$(1)-$(2)
test-matrix-columns-$(1)-$(2):
	@if [ "$$(DEV_MODE)$$(HAVE_$(1)_$(2))" = "11" ]; then \
	    printf '%s' "| d · r "; \
	fi


# run tests
scmtest-$(1)-$(2):
	@if [ "$$(DEV_MODE)$$(HAVE_$(1)_$(2))" = "11" ]; then \
	    $$(call test-scm,$$(TEST),$(1),$(2),$$(QEMU_$(1)_$(2)),tmp/olvm-$(3)-debug,debug); \
	    $$(call test-scm,$$(TEST),$(1),$(2),$$(QEMU_$(1)_$(2)),tmp/olvm-$(3)-release,release); \
	fi

scmtest: scmtest-$(1)
scmtest-$(1): scmtest-$(1)-$(2)
endef

# header
test-matrix-header:
test-matrix-subheader:
test-matrix-columns:

define arch-header-template
test-matrix-header-$(1):
ifeq ($$(DEV_MODE),1)
	@#w=$$$$(( 8 * $$(words $$(filter 1,$$(foreach l,$(3),$$(HAVE_$(1)_$$(l))))) - 1 )); echo "$$$$w" '$(1) $(2)'
	@w=$$$$(( 8 * $$(words $$(filter 1,$$(foreach l,$(3),$$(HAVE_$(1)_$$(l))))) - 1 )); [ "$$$$w" -gt -1 ] && printf '|%-*s' "$$$$w" '$(2)' || true
endif

test-matrix-header: test-matrix-header-$(1)
test-matrix-subheader: test-matrix-subheader-$(1)
test-matrix-columns: test-matrix-columns-$(1)
endef

# -------------------------------------------
# tier 1
-include extras/platforms/host.mk         # dev machine host
-include extras/platforms/x86-32.mk
-include extras/platforms/x86-64.mk
-include extras/platforms/aarch64.mk      # arm64
-include extras/platforms/aarch64-be.mk   # arm64 big endian
-include extras/platforms/armv5.mk        # arm, just old one arm
-include extras/platforms/armv7hf.mk      # arm with hardware fpu
-include extras/platforms/armebv7hf.mk    # big endian arm

# tier 2
#  mips linux
-include extras/platforms/mips.mk         # mips 32
-include extras/platforms/mipsel.mk       # mipsel 32
-include extras/platforms/mipsr6el.mk     # mipsel 32, grealy reworked
-include extras/platforms/mips64.mk       # mips 64
-include extras/platforms/mips64el.mk     # mipsel 64
-include extras/platforms/mips64-n32.mk   # mips 64, but with 32 pointers
-include extras/platforms/mips64el-n32.mk   # mipsel 64, but with 32 pointers
-include extras/platforms/mips64r6el-n32.mk # mipsel 64, but with 32 pointers, grealy reworked

#  ppc linux
-include extras/platforms/ppc.mk
-include extras/platforms/ppc64.mk
-include extras/platforms/ppc64le.mk

-include extras/platforms/riscv32.mk
-include extras/platforms/riscv64.mk

# other exotic platforms
-include extras/platforms/m68k.mk
-include extras/platforms/microblaze.mk
-include extras/platforms/microblazeel.mk
-include extras/platforms/s390x.mk
-include extras/platforms/sh4.mk
-include extras/platforms/sh4eb.mk
-include extras/platforms/sparc.mk
-include extras/platforms/sparc64.mk
-include extras/platforms/xtensa.mk

# ?
# -include extras/platforms/alpha.mk

# x86 win(e)
# -include extras/platforms/win(e).mk

# -------------------------------------------

## android (any)
#ifeq ($(shell adb devices 2>/dev/null | awk 'NR>1 {print}' | grep -q "device" && echo "Device connected" || echo "No device found"),Device connected)
#HAVE_ANDROID ?= 1
#endif

# -------------------------------------------
# zero unassigned platforms (deprecated)
HAVE_ANDROID ?= 0

# -- file list scripts -----
define find
	$(shell find "$1" -maxdepth 1 -name "$2" -print0 | sed 's/^|$/"/g')
endef

# -- build scripts ---------
define build-olvm
	@echo "------------------------------------------------------------------------------"
	@printf "\n$@:\n   "
	$(CC) src/olvm.c \
	   extensions/ffi.c -Iincludes \
	   $2 -o $1
endef

# -- scm <- scm.ok -------------------------------------------
# name, platform, target, status
# runner is a "test group"
define notify
	[ -z "$(BACKEND_URL)" ] || \
	curl -s "$(BACKEND_URL)" -X PUT \
	     -H 'Content-Type: application/json' \
	     -d "{'session':$(SESSION), 'runner':'$(RUNNER)', 'test':'$1', 'os':'$2', 'arch':'$3', 'runtime':'$4', 'profile':'$5', 'status':$6}"
endef

# $1 - test file
# $2 - arch
# $3 - runtime

# $4 - qemu or wine (launcher)
# $5 - test binary

# $6 - debug/release
# $7 - diff options
define test-scm # testfile wine-or-something executable platform debug/release executable-suffix diff-options # TEST=test-filename
	echo "$1 : $2 : $3 : $4 : $5 : $6 : $7" >> tmp/check.log;\
	if ([ -f $5 ]); then\
	    echo "    $4  $5 repl --home=libraries:$(TEST_HOME) $1" >> tmp/check.log;\
	    if ([ -f $1.in ] && $4 $5 repl --home=libraries:$(TEST_HOME) $1 <$1.in 2>&1 \
	                     || $4 $5 repl --home=libraries:$(TEST_HOME) $1 2>&1) \
	            | diff $7 - $1.ok >/dev/null; then\
	        printf \|$(ok) ;\
	        $(call notify,$1,$(or $(OS),Linux),$2,$3,$6,1) ;\
	    else \
	        printf \|$(fail);\
	        echo $5 $1 - $4 - $8: $1 >> $(FAILMARK);\
	        $(call notify,$1,$(or $(OS),Linux),$2,$3,$6,0) ;\
	    fi;\
	    true; \
	fi
endef

.PHONY: scmtest

%.scm.ok: %.scm
ifeq ($(DEV_MODE),0)   # native binaries
	$(call test-scm,$^,,tmp/$(EXECUTABLE),native,debug)
	$(call test-scm,$^,,tmp/$(EXECUTABLE),native,release)
else                # multiplatform mode
	TEST=$^ $(MAKE) -s scmtest
endif

# -- bin <- bin.ok ------------------------------------------
# define bintestok
# 	@if ([ -f $1 ]); then\
# 		if ([ -f $^.in ] && $3 $1 $^ --home=libraries <$^.in || $3 $1 $^ --home=libraries) | diff $4 - $^.ok >/dev/null; then\
# 			printf \|$(ok) ;\
# 		else \
# 			printf \|$(fail);\
# 			touch $(FAILMARK);\
# 		fi;\
# 	fi
# endef

# %.bin.ok: %.bin
# ifeq ($(DEV_MODE),1) # main development platform, special case
# ifeq ($(HAS_32CDEFS),1)
# 	$(call bintestok,$(vm)d32,debug-32)
# 	$(call bintestok,$(vm)r32,release-32)
# endif
# ifeq ($(HAS_64CDEFS),1)
# 	$(call bintestok,$(vm)d64,debug-64)
# 	$(call bintestok,$(vm)r64,release-64)
# endif
# ifeq ($(HAVE_MINGW32)$(HAVE_WINE),11)
# 	$(call bintestok,$(vm)32d.exe,win-debug-32,$(WINE),--strip-trailing-cr)
# 	$(call bintestok,$(vm)32r.exe,win-release-32,$(WINE),--strip-trailing-cr)
# endif
# ifeq ($(HAVE_MINGW64)$(HAVE_WINE),11)
# 	$(call bintestok,$(vm)64d.exe,win-debug-64,$(WINE),--strip-trailing-cr)
# 	$(call bintestok,$(vm)64r.exe,win-release-64,$(WINE),--strip-trailing-cr)
# endif
# else # default case
# 	$(call bintestok,$(vm)d,debug)
# 	$(call bintestok,$(vm)r,release)
# endif
# 	@printf "|\n"

# -------------------------------------------------
# -=( tests )=-------------------------------------
.PHONY: tests
.SILENT: tests

define table-header
	set -e
	: header line 1
	printf "| %-$1s" `uname`
	if [ "$(DEV_MODE)" = "1" ]; \
	then \
	: main development platform, special case;\
		$(MAKE) -s test-matrix-header;\
	else \
	: regular platform ;\
		printf "| %-7s " Native ;\
	fi
	printf "|\n"

	: header line 2
	printf "|%-$1s " ""
	if [ "$(DEV_MODE)" = "1" ]; \
	then \
	: main development platform, special case;\
		$(MAKE) -s test-matrix-subheader;\
	else \
	: regular platform ;\
		printf "|dbg.|rel." ;\
	fi
	printf "|\n"

	: header line 3
	printf "|%-$1s " "    Test Name:"
	if [ "$(DEV_MODE)" = "1" ]; \
	then \
	: main development platform, special case;\
		$(MAKE) -s test-matrix-columns;\
	else \
	: regular platform ;\
		printf "|dbg.|rel." ;\
	fi
	printf "|\n"
endef

# return 1 if test failed, check test running with unique id
# fail flag

tests:
	rm -f $(FAILMARK)
	$(eval F1LEN=$(shell for F in $(TEST_FILES); do echo $${#F}; done |sort -n| tail -1))
	$(call table-header, $(F1LEN))
	for F in $(filter %.scm %.bin,$(TESTS)); do \
	   if [ -e $$F.ok ] ;then \
	      printf "|%-$(F1LEN)s " "$$F" |sed 's/ /*/; s/ /./g; s/*/ /' ;\
	      FAILMARK=$(FAILMARK) EXECUTABLE=$(EXECUTABLE) RUNNER=$(RUNNER) SESSION=$(SESSION) VERSION=$(VERSION) \
	         $(MAKE) -s -B $$F.ok;\
	      printf "|\n";\
	   fi ;\
	done
	case `test -f $(FAILMARK); echo $$?` in\
	   0) echo "$(red)FAILED!$(done)";;\
	   1) echo "$(green)passed!$(done)";;\
	esac

endif

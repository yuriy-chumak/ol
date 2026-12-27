# headers
$(eval $(call arch-header-template,AMD64, host,system))

# tests
TOOLCHAIN_AMD64_system :=
CC_AMD64_system := $(shell which gcc)
SYSROOT_AMD64_system :=
QEMU_AMD64_system :=

$(eval $(call arch-libc-template,AMD64,system,amd64-glibc,,))

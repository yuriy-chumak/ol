# headers
$(eval $(call arch-header-template,MIPS64, mips64,glibc musl uclibc))

# tests (we use manually built mips64, not a bootlin one)
TOOLCHAIN_MIPS64_glibc := /opt/Bootlin/mips64-glibc/host/
$(eval $(call arch-libc-template,MIPS64,glibc,mips64-glibc,mips64-buildroot-linux-gnu,qemu-mips64))
TOOLCHAIN_MIPS64_musl := /opt/Bootlin/mips64-musl/host/
$(eval $(call arch-libc-template,MIPS64,musl,mips64-musl,mips64-buildroot-linux-musl,qemu-mips64))
TOOLCHAIN_MIPS64_uclibc := /opt/Bootlin/mips64-uclibc/host/
$(eval $(call arch-libc-template,MIPS64,uclibc,mips64-uclibc,mips64-buildroot-linux-uclibc,qemu-mips64))

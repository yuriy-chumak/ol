# headers
$(eval $(call arch-header-template,MIPS64EL, mips64el,glibc musl uclibc))

# tests (we use manually built mips64, not a bootlin one)
TOOLCHAIN_MIPS64EL_glibc := /opt/Bootlin/mips64el-glibc/host/
$(eval $(call arch-libc-template,MIPS64EL,glibc,mips64el-glibc,mips64el-buildroot-linux-gnu,qemu-mips64el))
TOOLCHAIN_MIPS64EL_musl := /opt/Bootlin/mips64el-musl/host/
$(eval $(call arch-libc-template,MIPS64EL,musl,mips64el-musl,mips64el-buildroot-linux-musl,qemu-mips64el))
TOOLCHAIN_MIPS64EL_uclibc := /opt/Bootlin/mips64el-uclibc/host/
$(eval $(call arch-libc-template,MIPS64EL,uclibc,mips64el-uclibc,mips64el-buildroot-linux-uclibc,qemu-mips64el))

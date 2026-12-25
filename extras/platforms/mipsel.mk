# headers
$(eval $(call arch-header-template,MIPSEL,mips32el,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPSEL,glibc,mips32el-glibc,mipsel-buildroot-linux-gnu,qemu-mipsel))
$(eval $(call arch-libc-template,MIPSEL,musl,mips32el-musl,mipsel-buildroot-linux-musl,qemu-mipsel))
$(eval $(call arch-libc-template,MIPSEL,uclibc,mips32el-uclibc,mipsel-buildroot-linux-uclibc,qemu-mipsel))

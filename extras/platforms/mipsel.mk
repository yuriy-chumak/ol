# headers
$(eval $(call arch-header-template,MIPSEL, mipsel,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPSEL,glibc,mips32el-glibc,mipsel-buildroot-linux-gnu,qemu-mipsel -cpu 24Kf))
$(eval $(call arch-libc-template,MIPSEL,musl,mips32el-musl,mipsel-buildroot-linux-musl,qemu-mipsel -cpu 24Kf))
$(eval $(call arch-libc-template,MIPSEL,uclibc,mips32el-uclibc,mipsel-buildroot-linux-uclibc,qemu-mipsel -cpu 24Kf))

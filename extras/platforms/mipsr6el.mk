# headers
$(eval $(call arch-header-template,MIPSR6EL, mipsr6el,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPSR6EL,glibc,mips32r6el-glibc,mipsel-buildroot-linux-gnu,qemu-mipsel -cpu mips32r6-generic))
$(eval $(call arch-libc-template,MIPSR6EL,musl,mips32r6el-musl,mipsel-buildroot-linux-musl,qemu-mipsel -cpu mips32r6-generic))
$(eval $(call arch-libc-template,MIPSR6EL,uclibc,mips32r6el-uclibc,mipsel-buildroot-linux-uclibc,qemu-mipsel -cpu mips32r6-generic))


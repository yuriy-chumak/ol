# headers
$(eval $(call arch-header-template,MIPS64EL32, mips64el-n32,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPS64EL32,glibc,mips64el-n32-glibc,mips64el-buildroot-linux-gnu,qemu-mipsn32el -cpu 5KEf))
$(eval $(call arch-libc-template,MIPS64EL32,musl,mips64el-n32-musl,mips64el-buildroot-linux-musl,qemu-mipsn32el -cpu 5KEf))
$(eval $(call arch-libc-template,MIPS64EL32,uclibc,mips64el-n32-uclibc,mips64el-buildroot-linux-uclibc,qemu-mipsn32el -cpu 5KEf))


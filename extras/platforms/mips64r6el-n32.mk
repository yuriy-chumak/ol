# headers
$(eval $(call arch-header-template,MIPS64R6EL32, mips64r6el-n32,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MIPS64R6EL32,glibc,mips64r6el-n32-glibc,mips64el-buildroot-linux-gnu,qemu-mipsn32el -cpu I6400))
$(eval $(call arch-libc-template,MIPS64R6EL32,musl,mips64r6el-n32-musl,mips64el-buildroot-linux-musl,qemu-mipsn32el -cpu I6400))
$(eval $(call arch-libc-template,MIPS64R6EL32,uclibc,mips64r6el-n32-uclibc,mips64el-buildroot-linux-uclibc,qemu-mipsn32el -cpu I6400))

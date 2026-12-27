# headers
$(eval $(call arch-header-template,X86_64, x86_64,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,X86_64,glibc,x86-64-glibc,x86_64-buildroot-linux-gnu,qemu-x86_64))
$(eval $(call arch-libc-template,X86_64,musl,x86-64-musl,x86_64-buildroot-linux-musl,qemu-x86_64))
$(eval $(call arch-libc-template,X86_64,uclibc,x86-64-uclibc,x86_64-buildroot-linux-uclibc,qemu-x86_64))


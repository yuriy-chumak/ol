# headers
$(eval $(call arch-header-template,X86_32, i686,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,X86_32,glibc,x86-i686-glibc,i686-buildroot-linux-gnu,qemu-i386))
$(eval $(call arch-libc-template,X86_32,musl,x86-i686-musl,i686-buildroot-linux-musl,qemu-i386))
$(eval $(call arch-libc-template,X86_32,uclibc,x86-i686-uclibc,i686-buildroot-linux-uclibc,qemu-i386))


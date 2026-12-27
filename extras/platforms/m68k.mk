# headers
$(eval $(call arch-header-template,M68K, m68k,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,M68K,glibc,m68k-68xxx-glibc,m68k-buildroot-linux-gnu,qemu-m68k))
$(eval $(call arch-libc-template,M68K,musl,m68k-68xxx-musl,m68k-buildroot-linux-musl,qemu-m68k))
$(eval $(call arch-libc-template,M68K,uclibc,m68k-68xxx-uclibc,m68k-buildroot-linux-uclibc,qemu-m68k))

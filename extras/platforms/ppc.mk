# headers
$(eval $(call arch-header-template,PPC,powerpc,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,PPC,glibc,powerpc-440fp-glibc,powerpc-buildroot-linux-gnu,qemu-ppc))
$(eval $(call arch-libc-template,PPC,musl,powerpc-440fp-musl,powerpc-buildroot-linux-musl,qemu-ppc))
$(eval $(call arch-libc-template,PPC,uclibc,powerpc-440fp-uclibc,powerpc-buildroot-linux-uclibc,qemu-ppc))

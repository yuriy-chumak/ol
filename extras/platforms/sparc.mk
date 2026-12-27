# headers
$(eval $(call arch-header-template,SPARC, sparc,uclibc))

# tests
$(eval $(call arch-libc-template,SPARC,uclibc,sparcv8-uclibc,sparc-buildroot-linux-uclibc,qemu-sparc))

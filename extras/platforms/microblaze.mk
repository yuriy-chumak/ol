# headers
$(eval $(call arch-header-template,MICROBLAZE, microblaze,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MICROBLAZE,glibc,microblazebe-glibc,microblaze-buildroot-linux-gnu,qemu-microblaze))
$(eval $(call arch-libc-template,MICROBLAZE,musl,microblazebe-musl,microblaze-buildroot-linux-musl,qemu-microblaze))
$(eval $(call arch-libc-template,MICROBLAZE,uclibc,microblazebe-uclibc,microblaze-buildroot-linux-uclibc,qemu-microblaze))

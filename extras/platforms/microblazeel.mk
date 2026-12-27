# headers
$(eval $(call arch-header-template,MICROBLAZEEL, microblaze,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,MICROBLAZEEL,glibc,microblazeel-glibc,microblazeel-buildroot-linux-gnu,qemu-microblazeel))
$(eval $(call arch-libc-template,MICROBLAZEEL,musl,microblazeel-musl,microblazeel-buildroot-linux-musl,qemu-microblazeel))
$(eval $(call arch-libc-template,MICROBLAZEEL,uclibc,microblazeel-uclibc,microblazeel-buildroot-linux-uclibc,qemu-microblazeel))

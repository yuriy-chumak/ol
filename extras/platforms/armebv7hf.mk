# headers
$(eval $(call arch-header-template,ARMEBV7HF, armebv7hf,glibc musl uclibc))

# tests
$(eval $(call arch-libc-template,ARMEBV7HF,glibc,armebv7-eabihf-glibc,armeb-buildroot-linux-gnueabihf,qemu-armeb -cpu cortex-a15))
$(eval $(call arch-libc-template,ARMEBV7HF,musl,armebv7-eabihf-musl,armeb-buildroot-linux-musleabihf,qemu-armeb -cpu cortex-a15))
$(eval $(call arch-libc-template,ARMEBV7HF,uclibc,armebv7-eabihf-uclibc,armeb-buildroot-linux-uclibcgnueabihf,qemu-armeb -cpu cortex-a15))

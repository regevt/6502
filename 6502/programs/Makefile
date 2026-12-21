SOURCE_FILES = $(wildcard *.s)
PROGRAMS = $(addsuffix .bin, $(basename $(SOURCE_FILES)))

all: $(PROGRAMS)

%.bin: %.o ../boot/generated/rom_defs.o
	ld65 -o $@ -C program.cfg --dbgfile $(<:.o=.dbg) $^

# --create-dep lists the files each program includes (the font, video.inc,
# converted images...), so a program is rebuilt when one of them changes.
%.o: %.s
	ca65 $< --cpu 65C02 --debug-info --create-dep $*.d

-include $(SOURCE_FILES:.s=.d)

# Keep the .o files (make would delete them as intermediate files), so an
# unchanged program is not assembled again.
.SECONDARY: $(SOURCE_FILES:.s=.o)

clean:
	rm -f *.o *.bin *.dbg *.d

clean.build:
	rm -f *.o *.dbg *.d

.PHONY: all


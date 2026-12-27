# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

SOURCE_FILES = $(wildcard *.s)
PROGRAMS = $(addsuffix .bin, $(basename $(SOURCE_FILES)))
# The same with the load address (START) in front, for the SD card.
PRG_FILES = $(PROGRAMS:.bin=.prg)

# Routines that are not in the ROM, assembled on their own into a library:
# hardware drivers (../boot/hardware) and utilities (../boot/utils). A program
# gets a module from it only when it imports one of the module's names, so
# the others don't grow.
LIB_SOURCES = ../boot/hardware/SD.s ../boot/utils/console.s
LIB_OBJECTS = $(notdir $(LIB_SOURCES:.s=.o))
LIB = hardware.lib

# Where make finds the library's sources.
vpath %.s $(sort $(dir $(LIB_SOURCES)))

# Where programs go, and that address as printf wants it: low byte first, octal.
START = $$0400
START_BYTES = \000\004
# The editor goes at the top of memory, as the text it edits is at $0400.
edit.bin edit.prg: START = $$6400
edit.bin edit.prg: START_BYTES = \000\144

all: $(PROGRAMS) $(PRG_FILES)

# Sources are passed with full paths so errors name files by full path
# (VS Code's problem matcher in .vscode/tasks.json relies on it).
%.bin: %.o ../boot/generated/rom_defs.o $(LIB)
	ld65 -o $@ -C $(CURDIR)/program.cfg -S '$(START)' --dbgfile $(<:.o=.dbg) $^

%.prg: %.bin
	printf '$(START_BYTES)' | cat - $< > $@

# --create-dep lists the files each program includes (the font, video.inc,
# converted images...), so a program is rebuilt when one of them changes.
%.o: %.s
	ca65 $(CURDIR)/$< -o $@ --cpu 65C02 --debug-info --create-dep $*.d

$(LIB_OBJECTS): %.o: %.s
	ca65 $(abspath $<) -o $@ --cpu 65C02 --debug-info --create-dep $*.d

$(LIB): $(LIB_OBJECTS)
	rm -f $@
	ar65 a $@ $^

-include $(SOURCE_FILES:.s=.d) $(LIB_OBJECTS:.o=.d)

# Keep the .o files (make would delete them as intermediate files), so an
# unchanged program is not assembled again.
.SECONDARY: $(SOURCE_FILES:.s=.o) $(LIB_OBJECTS)

clean:
	rm -f *.o *.bin *.prg *.dbg *.d *.lib

clean.build:
	rm -f *.o *.dbg *.d *.lib

.PHONY: all


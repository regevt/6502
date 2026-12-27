# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

# Sources are passed with full paths so errors name files by full path
# (VS Code's problem matcher in .vscode/tasks.json relies on it).
basic.bin: min_mon.o
	ld65 -o basic.bin \
		-C $(CURDIR)/basic.cfg \
		min_mon.o

min_mon.o: min_mon.s basic.s ../boot/hardware/ps2.s
	ca65 --cpu 65C02 --feature labels_without_colons -l min_mon.lst -o min_mon.o $(CURDIR)/min_mon.s
clean:
	rm -f min_mon.o min_mon.lst basic.bin *.dbg

clean.build:
	rm -f min_mon.o min_mon.lst *.dbg


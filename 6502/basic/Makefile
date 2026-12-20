
basic.bin: min_mon.o
	ld65 -o basic.bin \
		-C basic.cfg \
		min_mon.o

min_mon.o: min_mon.s basic.s
	ca65 --cpu 65C02 --feature labels_without_colons -l min_mon.lst min_mon.s
clean:
	rm -f min_mon.o min_mon.lst basic.bin *.dbg

clean.build:
	rm -f min_mon.o min_mon.lst *.dbg


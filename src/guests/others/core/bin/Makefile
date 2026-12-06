all: byte 

byte:
	dune build rfsmc.exe

test:
	dune exec -- ./rfsmc.exe -dump_typed -dump_static -sim ./tests/gensig/main.fsm

clean:
	dune clean

clobber: clean
	@rm -f *~

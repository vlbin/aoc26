EXE = ./lib/day$(d)/day$(d).exe

.PHONY: run test

run:
	dune exec $(EXE) -- inputs/day$(d)

test:
	dune exec $(EXE) -- inputs/day$(d)_test

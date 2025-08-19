SOURCES =	src/utils.ml \
			src/operator.ml \
			src/value.ml \
			src/polynome.ml \
			src/node.ml \
			src/evalNode.ml \
			src/printNode.ml \
			src/factorizeNode.ml \
			src/cenv.ml \
			src/cparser.ml \
			src/interpret.ml \
			src/test.ml
			# src/main.ml

RESULT =	computor-v2
LIBS = unix
OCAMLFLAGS = -I +unix
OCAMLNLDFLAGS = $(OCAMLFLAGS)

all: native-code

test: all
	./$(RESULT)

re: clean all

.PHONY: all test re
-include OCamlMakefile

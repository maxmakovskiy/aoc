ocamlopt -g -o solution solution.ml
valgrind --tool=callgrind --callgrind-out-file=callgrind.out ./solution

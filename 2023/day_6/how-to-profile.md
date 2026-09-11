# How to profile program written in OCaml 

### Before we start

There is two way we can profile:
- execution counts: how many times each function is called
- time profiling: how long (in real life) CPU spends executing each function


### Time profiling

##### Compile for profiling

Let's say the source file of the program we want to profile has name `solution.ml`.

```
ocamlopt -g -o solution solution.ml
```

##### Profile

```
valgrind --tool=callgrind ./solution
callgrind_annotate callgrind.out.<pid>
callgrind_annotate --inclusive=yes callgrind.out.<pid>
callgrind_annotate --tree=both --inclusive=yes callgrind.out.<pid>
```



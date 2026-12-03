# --- Day 3: Foggy Forest ---

Couldn't really figure out a fun limitation to apply today. Representing the trees as bits felt natural, but I already
(ab)used `std::bitset` back in [2015/day6](../../2015/day6). So I figured that heck, C has `_BitInt` nowadays, so let's try
that then.

```
% make run
The answer to the first part is: 303
```

```
% hyperfine -r 10000 ./day03
Benchmark 1: ./day03 (10000 runs)
                mean     ±       σ          min     …     max
  Wall Time    218.4 µs  ±    19.6 µs     204.7 µs  …   460.1 µs
  Memory         4.3 MiB ±     0.5 MiB      3.3 MiB …     5.0 MiB
```

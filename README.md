# 🎅🎄🎁 Advent of Code 2026 🎁🎄🎅

This year, I did Advent of Code in Fortran. I thought this was a dead language, but I see there is a 2023 standard, so clearly someone still maintains code written in it.  If nothing else, it is an important language for historical reasons and I look forward to becoming fluent in it.

## Build Instructions

No fancy build systems here.  Don't forget to include the utility and solver modules when compiling.  Example for day 1:

```
gfortran -std=f2023 aoc_utils.f90 day1_solver.f90 day1.f90 -o ./bin/day1
```


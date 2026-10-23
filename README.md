---
title: Assignment 2 - Minzinc-Lite
author: FIT2102 Programming Paradigms
margin: 1inch
---

Please do not change the names of the functions defined in the Assignment.hs file. You may (and are highly encouraged) to implement your parsers **alongside** these pre-defined functions.

## Running the Code

```
$ stack test
```

This will generate the output files using the sample input MiniZinc files, by running your code.

All example MiniZinc files are stored within `examples/inputs` and the output of your parser will be saved in `examples/output`.

## Running the Interactive Page

In the Haskell folder run:

```
$ stack run
```

In a separate terminal, in the javascript folder run:

```
$ npm i
$ npm run dev
```

You can type in to the LHS of the webpage and inspect the generated solution.

## Part E: Extensions

### 1. Faster solving: macros fail early on partial assignments

The solver already checks every constraint after each variable is picked
(`noneBroken` in `search`). On top of that, macros don't wait for all of
their values before failing:

- **`allDifferent`** (`evalConstraint p (AllDifferent items)`): if two of the
  values that are already known are equal, it is `Just False` straight away,
  even while other values are still unknown. `itemValues` gives one
  `Maybe Int` per item, so `catMaybes` keeps only the known ones.
- **`all`** (`evalConstraint p (All rules)`): if any rule is already
  `Just False`, the whole `all` is `Just False` straight away.

`any` is not cut early, because it can only be false once every rule is known.

**Why it matters:** in N-Queens, `allDifferent(i in 1..n)(q[i] + i)` used to
wait until all 8 queens were placed. Now two queens on the same diagonal are
rejected as soon as the second one is placed, so whole branches of the search
are skipped.

**Result:** the provided 8-queens model with `solve minimize q[1];` went
from not finishing to solving in under a second.

Try it on the web page:

```
int: n = 8;
array[1..n] of var 1..n: q;
constraint allDifferent(q);
constraint allDifferent(i in 1..n)(q[i] + i);
constraint allDifferent(i in 1..n)(q[i] - i);
solve minimize q[1];
```

### 2. More flexible parsing

- **Any statement order:** declarations and constraints can be mixed, e.g.
  `var 1..3: x; constraint x > 1; var 1..3: y; solve satisfy;`.
  `miniZincParser` reads each statement as `Left` (declaration) or `Right`
  (constraint) and splits them with `partitionEithers`. `declaredFirst`
  still checks every rule only uses names declared above it.
- **Expressions in ranges:** bounds can be expressions of constants and loop
  variables, e.g. `all(i in 1..n-1)(q[i] < q[i+1])` or nested generators
  like `all(i in 1..n)(all(j in i+1..n)(q[i] != q[j]))`.

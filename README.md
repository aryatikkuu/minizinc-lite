# MiniZinc-Lite

A small constraint solver written in **Haskell**. You describe a puzzle
(variables, rules and a goal) in a cut-down version of the
[MiniZinc](https://www.minizinc.org/) language, and the solver finds an
answer. A **TypeScript + RxJS** web page lets you type models and see
solutions live.

Built in pure functional style: parser combinators, `Maybe`/`Either` for
failure, and lazy backtracking search with the list monad.

```
int: n = 8;
array[1..n] of var 1..n: q;
constraint allDifferent(q);
constraint allDifferent(i in 1..n)(q[i] + i);
constraint allDifferent(i in 1..n)(q[i] - i);
solve minimize q[1];
```

```json
{"q[1]":"1","q[2]":"5","q[3]":"8","q[4]":"6","q[5]":"3","q[6]":"7","q[7]":"2","q[8]":"4"}
```

*8-Queens: no two queens share a column or diagonal. Solves in under a
second.*

## What it supports

| Feature | Example |
|---|---|
| Constants | `int: n = 3;` |
| Variables with ranges or sets | `var 1..n: x;`, `var {1, 3, 5}: y;` |
| Arrays | `array[1..n] of var 1..9: q;` |
| Arithmetic with correct precedence | `x + 2 * y ^ 2 - -z / 3` |
| Comparisons | `x != y`, `a <= b`, `c > d` |
| Macros with generators | `all(i in 1..n-1)(q[i] < q[i+1])` |
| | `any(...)`, `allDifferent(...)`, `sum`/`min`/`max(...)` |
| Goals | `solve satisfy;`, `solve maximize x - y;`, `solve minimize q[1];` |
| Any statement order | declarations and constraints can be mixed |
| Validation | undeclared names, duplicates and empty domains are rejected |

## How it works

```
model text ──► parser ──► ADT ──► search ──► best answer ──► JSON
              (Parser a)          (list monad)
```

**1. Parsing (`Haskell/src/Assignment.hs`)**

- Built from small parser combinators (`tok`, `charTok`, `<|>`, `many`),
  combined with `do` notation.
- Left-associative operators use `chain` (a `foldl`), and `^` is
  right-associative. Precedence comes from layering the parsers.
- Each statement parses as `Left` (declaration) or `Right` (constraint) and
  is split with `partitionEithers`, so statements can come in any order.
  Checks then make sure every name is declared before it is used.

**2. Solving**

- Constraints evaluate to `Maybe Bool`. `Nothing` means "not decided yet",
  because some variables have no value so far.
- The search picks one variable at a time, and after each pick it drops any
  branch where a rule is already `Just False`.
- Macros fail early. `allDifferent` rejects a repeat among the values it
  already knows, and `all` fails as soon as one rule fails. This prunes
  whole subtrees, which turned 8-Queens from not finishing into under a
  second.
- Laziness means `satisfy` stops at the first answer, and
  `maximize`/`minimize` compare the scores of all valid answers.

**3. Server and frontend**

- `Haskell/app/Main.hs`: a Scotty server with one `POST` endpoint that
  parses, solves and returns JSON. It can also save the solution to a
  timestamped file.
- `JS/src/main.ts`: an RxJS stream (`merge`, `scan`, `switchMap`) that sends
  the model to the server when you click Run or Save and shows the answer.

## Running it

You need [Stack](https://docs.haskellstack.org/) and Node.js.

```bash
cd Haskell
stack test    # runs the example models in examples/inputs
stack run     # starts the solver server on port 3000
```

In a second terminal:

```bash
cd JS
npm install
npm run dev   # open http://localhost:5173
```

## Credits

This was built for FIT2102 Programming Paradigms at Monash University
(2026). The base parser combinator library (`Parser.hs`, `Instances.hs`),
the test harness and the frontend skeleton came from the unit's teaching
team. The MiniZinc-Lite parser, the solver, the save feature and the
extensions are my own work.

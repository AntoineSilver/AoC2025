# Day 7 -- Trash Compactor

**Problem:** <https://adventofcode.com/2025/day/7>

## Part 1: Counting Splits

### Problem Statement

For this day we again have some kind of cellular automaton, represented by text
as:

```text
.......S.......
...............
.......^.......
...............
......^.^......
...............
.....^.^.^.....
...............
....^.^...^....
...............
...^.^...^.^...
...............
..^...^.....^..
...............
.^.^.^.^.^...^.
...............
```

Using the language of the problem, this grid represents a _manifold_ in which a
_tachyon beam_ propagates from top to bottom via the following rules:

- The tachyon beam (represented by `|`) starts at `S`.
- If the cell underneath a beam is empty (`.`), it becomes a beam (`|`).
- If the cell underneath a beam is a splitter (`^`), the two adjacent cells to
  the splitter become beams (i.e. `.^.` becomes `|^|`). Note that the adjacent
  cells are always empty.

Under these rules the manifold represented above becomes:

```text
.......S.......
.......|.......
......|^|......
......|.|......
.....|^|^|.....
.....|.|.|.....
....|^|^|^|....
....|.|.|.|....
...|^|^|||^|...
...|.|.|||.|...
..|^|^|||^|^|..
..|.|.|||.|.|..
.|^|||^||.||^|.
.|.|||.||.||.|.
|^|^|^|^|^|||^|
|.|.|.|.|.|||.|
```

In the first part of this problem we have to count the number of times the laser
splits (in this example, the answer is 21).

### Types & Parsing

#### Types

To represent this grid we will again use the `Massiv` library (note that
`Data.Massive.Array` is imported as `A`) and therefore we use the same trick as
in [day 4](./Day04.md) to represent the cell types as an `int`:

```haskell
{{#include ../../code/Day07.hs:types}}
```

Note that this time we wrap an `Int` instead of `Word8` since we will actually
use an integer _beam value_ for the second part of this problem. We hence use
the following mapping:

- `-1` is a `Splitter`
- `0` is empty (or, equivalently, a beam with strength 0)
- `1` is a beam (of strength 1)
- any positive number `x` is a beam with beam value `x`

We also create the mutable array type `MManifold s` (which uses the ST monad),
which we will later use to propagate the beam using a (temporary) mutable
version of the array.

#### Parsing

Parsing the input is very simple and does not need any new techniques. We only
note the fact that we can treat `S` identically to a beam `|` (of strength 1):

```haskell
{{#include ../../code/Day07.hs:parsing}}
```

### Solution

To solve this problem we will use a temporary mutable copy of the array. This
might sound impossible to implement in Haskell due to its nature as a pure
functional programming language, but it turns out that this is possible through
monads (specifically the ST monad)!

> [!NOTE] The ST Monad
>
> > [!TODO] To be upgraded into a "Haskell Trick"
>
> The ST monad is a monad that can be used to perform computations with mutable
> objects. Importantly (and contrary to some other monads, like `IO` for
> example), after the computation it can be _escaped_, allowing it to be used
> inside a pure (non-monadic) function.
>
> To give a brief overview on how the `ST` monad works, let us first look at its
> constructor: `ST s a`. `a` is the type of the contained data but what is `s`?
> Roughly speaking, the type `s` doesn't represent an object but is a _phantom_
> type (i.e. a type that only exists for the type checker) that ensures that we
> can not mix mutable objects from different ST treads. (See the
> [wiki](https://wiiki.haskell.org/Monad/ST) for more detail)
>
> Inside of the ST monad we can create and manipulate mutable variables (called
> _references_) via the following functions:
>
> ```haskell
> -- |A reference of type a to be used in an ST thread s
> data STRef s a
>
> -- |Create an STRef inside an ST thread
> newSTRef :: a -> ST s (STRef s a)
>
> -- |Read the current value of the reference
> readSTRef :: STRef s a -> ST s a
>
> -- |Write a new value into the reference
> writeSTRef :: STRef s a -> a -> ST s ()
>
> -- |Apply an in-place function on the reference
> modifySTRef :: STRef s a -> (a -> a) -> ST s ()
> ```
>
> Since `modifySTRef` is lazy, it can be subject to space leaks and stack
> overflows, hence there is also a strict version called `modifySTRef'`.
>
> As a simple example of the use of an ST monad inside of a pure function
> consider the following implementation of the Fibonacci function (found in the
> [wiki](https://wiki.haskell.org/Monad/ST)):
>
> ```haskell
> fibST :: Integer -> Integer
> fibST n =
>     if n < 2
>     then n
>     else runST $ do
>         xRef <- newSTRef 0
>         yRef <- newSTRef 1
>         fibST' n xRef yRef
>   where
>     fibST' :: Integer -> STRef s Integer -> STRef s Integer -> ST s Integer
>     fibST' 0 xRef _ = readSTRef xRef
>     fibST' n xRef yRef = do
>         xVal <- readSTRef xRef
>         yVal <- readSTRef yRef
>         writeSTRef xRef yVal
>         writeSTRef yRef $! xVal + yVal
>         fibST' (n - 1) xRef yRef
> ```
>
> Note that the `do`-notation makes this code very similar to imperative code
> (where reference behave similarly to pointers).

Our strategy for the first part of the problem will be to propagate the beam in
the manifold from top to bottom whilst counting the number of times a splitter
is encountered (via an `STRef`). Furthermore, we allow cells to contain multiple
beams by tracking its _beam value_. This does not change the result for the
first part of this problem and will allow us to easily solve the second part.

```haskell
{{#include ../../code/Day07.hs:propagate}}
```

Note that the use of `forM_` (technically, `Massiv.Array.forM_`, for better
performance), `when`, `STRef` and `do`-notation makes this code look very close
to imperative code but it is still functional and pure!

Using the `propagate` function, we easily obtain the solution to part 1:

```haskell
{{#include ../../code/Day07.hs:solution1}}
```

## Part 2: Counting Branches

### Problem Statement

For the second part of this problem, the manifold is now "_quantum_". In the
language of the problem, This means that there really is only one particle in
the beam and each time it encounters a splitter, it either goes left or right.
Our task is now to count all possible paths from the start to the bottom row.

### Solution

The naive method to solve this problem would be to iterate over each possible
choice at each splitter. However, the time cost of this method would be
exponential in the number of splitters! Instead, we will use the beam value we
introduced above.

Indeed, we can show that the beam value of a cell is exactly the number of
(distinct) paths that lead to this cell:

> [!PROOF] Beam Value = Number of Paths to a Cell
>
> Let us assume that this is true for all cells in a given row. Then, for the
> following row, the beam value follows the following rules:
>
> - Free cells take the value of the beam directly above.
> - Beam splitters add the value of the beam directly above them to the cells to
>   the left and right of the splitter.
>
> This is exactly the behaviour of the propagation of the number of paths to the
> cells in the next row. Therefore, if the beam value corresponds to the number
> of paths to each cell in the $n$-th row, it will propagate to the $(n+1)$-th
> row.
>
> At the first row, there is only one beam cell with value 1 (i.e. a single
> starting cell). Therefore, the property is trivially true for the $0$-th row.
> By induction, this property is therefore true on the whole manifold.

To count the total number of paths, we hence only need to sum all the beam
values at the last row of the manifold after propagating the beam through it:

```haskell
{{#include ../../code/Day07.hs:solution2}}
```

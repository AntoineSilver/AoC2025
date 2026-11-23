# Day 6 -- Trash Compactor

**Problem:** <https://adventofcode.com/2025/day/6>

> [!NOTE] Formula Break
>
> For this day it makes a lot of sense to already know about the second part
> when solving the first, so we will break the formula we have been following
> the last few days and solve both problem at once!

## Problem Statement

This days problem is very heavily based around parsing! (What a coincidence that
we introduced the basics of parsing in the previous day...) Our task is to read
the following math problem sheet:

```text
123 328  51 64
 45 64  387 23
  6 98  215 314
*   +   *   +
```

The problems are organized into columns where the numbers are supposed to be
summed or multiplied together depending on the symbol at the bottom. For the
first part of the problem, the numbers are read left to right (e.g. the first
problem is $123 + 45 + 6$) and for the second part they are read top to bottom
(e.g. the first problem is then $1 + 24 + 356$).

## Parsing the Data

### Column Widths

The first difficulty in this problem is to find the width of each problem
column. It turns out that by only looking at the first row we can not simply
determine the widths. For example:

```text
1  2  3
```

Could be part of any of these tables:

- 2,2,1:

  ```text
  1  2  3
  26 83 2
  +  *  +
  ```

- 1,2,2:

  ```text
  1  2  3
  2 83 26
  + * +
  ```

- 1,3,1:

  ```text
  1  2  3
  7 123 8
  + *   +
  ```

Thankfully, we can use the last line to find the desired widths: Simply count
the number of spaces that follow each operation symbol! Note however that for
the last symbol we need to add 1 to width. We hence start by building the parser
for the last line:

```haskell
{{#include ../../code/Day06.hs:opType}}

{{#include ../../code/Day06.hs:opLineParser}}
```

> [!NOTE] Magic Symbols & Type Classes (Part 1: Functor and Alternative)
>
> Let me take some time to explain some of the symbols (such as `<|>`, `<$>` and
> `<$`) used here. It turns out that they all come form very important type
> classes in Haskell. I will only give the most important details here but you
> can read more about them on
> [the wiki](https://wiki.haskell.org/Typeclassopedia).
>
> **➢ Functor (`<$>` and `<$`):**
>
> The operators `<$>` (also called `fmap`) and `<$` come from the `Functor` type
> class. While the name might seam intimidating, it could reasonably be
> understood as "container". To build a functor, you almost always just need a
> type like `F a` (for example `Maybe a` or `[a]`).
>
> Consider for example `Maybe a = Just a | Nothing`{:hs}, we can use it to
> contain an `Int` by just building `maybe3 = Just 3 :: Maybe Int`{:hs} or
> `nan = Nothing :: Maybe Int`{:hs}. A common operation might then be to apply
> some function, like `mulBy2 x = 2*x :: Int -> Int`{:hs} on an object of type
> `Maybe Int`{:hs}. We can do this by considering both cases of
> `Maybe Int`{:hs}: in case of `Just Int`{:hs}, simply apply the function on the
> contained data and in the case of `Nothing`{:hs}, return `Nothing`{:HS}. This
> is exactly what `<$>`{:hs} does! On our example we hence can perform
> `mulBy2 <$> maybe3 = Just 6`{:hs} and `mulBy2 <$> nan = Nothing`{:hs}!
>
> A special case of this operation is using a constant function (e.g.
> `always5 x = 5 :: a -> Int`). Using this type of function via `<$>` on a
> functor effectively overwrites the contained data. Since this is quite useful
> in practice, we give it a short cut: `<$`{:hs} which builds the constant
> function for us, e.g.: `5 <$ (Just 3) = Just 5`{:hs}. Note that `<$` doesn't
> just build `Just 5` but conserves the state of the functor, i.e.
> `5 <$ Nothing = Nothing`{:hs}.
>
> For parsers this is very useful since `<$>`{:hs} and `<$`{:hs} allow us to
> manipulate the data inside the parser. For example, `char '*'`{:hs} is a
> parser that fails except if the next character is `*` in which case it
> produces `'*' :: Char`{:hs}. Naturally this is not very useful, unless we then
> overwrite the value `'*'` with `Mul :: Operation`{:hs}, which `*` is supposed
> to represent.
>
> **➢ Alternative (`<|>`{:hs}):**
>
> The `<|>`{:hs} operator comes from the `Alternative` type class. The
> `Alternative` type class is a special case of the `Functor` class and can be
> used for anything that has a "fail" state. Writing `a <|> b`{:hs} means "Try
> `a`{:hs}, if that fails, try `b`{:hs}".
>
> It turns out that `Maybe a`{:hs} is also `Alternative`{:hs}: here objects can
> be either `Just a`{:hs} ("success" case) or `Nothing`{:hs} ("fail" case). Then
> `(Just 3) <|> (Just 5)`{:hs} returns `Just 3`{:hs} but
> `Nothing <|> (Just 5)`{:hs} returns `Just 5`{:hs}.
>
> Here `parserA <|> parserB`{:hs} means "make a new parser that first tries
> `parserA`{:hs} but if that fails try `parserB`{:hs}".

### Number Grid

Assuming we are able to parse the footer line and get the width of each block of
numbers, we now need to take widths and build the parser for the body. Here our
strategy will be to parse the blocks of numbers not as ready to use numbers
(i.e. parsing `12\n 3` into `12` and `3` or `1` and `23`) but rather into an
intermediate form of the type `[[Maybe Int]]`{:hs} (i.e. `12\n 3` becomes
`[[Just 1, Just 2], [Nothing, Just 3]]`{:hs}) which can later be turned into
numbers. For convenience we use the type aliases:

```haskell
{{#include ../../code/Day06.hs:NumCell}}
```

We build the body parser in stages:

- `numParser` parses a single digit (or space) to `Maybe Int`
- `numRowParser n` performs this parser `n` times (i.e. a row of a block with
  column width `n`)
- `bodyLineParser ns` parses a line made of columns whose widths are `ns` (which
  is a list).
- `bodyParser` parses multiple such lines and combines them into multiple
  `NumBoard` (For convenience, we make `bodyParser` use the full footer output
  (i.e. `[(Operation, Int)]`{:hs}) and make it produce the final outcome).

```haskell
{{#include ../../code/Day06.hs:bodyParser}}
```

> [!NOTE] Magic Symbols & Type Classes (Part 2: Applicative & Traversable)
>
> **➢ Applicative (`<*>` and `<*`):**
>
> For the body line parser we used a quite long sequence of operations
> containing two new operations: `<*>`{:hs} and `*>`{:hs}. These two operations
> come from the `Alternative`{:hs} type class. The alternative type class is an
> extension of the functor class where we where able to apply a function
> `foo :: a -> b`{:hs} to a contained object `f a`{:hs}. With applicative, we
> are also able to contain the function we want to apply, i.e. we can apply
> `f (a -> b)`{:hs} on `f a`{:hs}. The operator that performs this operation is
> `<*>`{:hs} (often called "apply").
>
> In the case of parsers, we could image a parser whose output is a function.
> Then, we can use `<*>` to apply this function on the outcome of another
> parser.
>
> Similarly to `(<$) :: a -> f b -> f a`{:hs} which allowed us to overwrite the
> content of a container, we can build `(*>) :: f a -> f b -> f b`{:hs} and
> `(<*) :: f a -> f b -> f a`{:hs} which combine `f a` and `f b` while keeping
> only the value contained in `f b` or `f a` respectively. We can give them the
> following model implementations:
>
> ```haskell
> x *> y = (id <$ x) <*> y
> x <* y = (const <$> x) <*> y
> ```
>
> Note that the pattern `(foo <$>  x) <*> y`{:hs} where
> `foo :: a ->  b -> c`{:hs} is common enough to deserve its own short function:
> `liftA2`{:hs}. You can think of `liftA2`{:hs} as a function that "lifts" `foo`
> to the applicative context, i.e. `liftA2 foo :: f a -> f b -> f c`{:hs}. This
> makes it similar to `fmap` (also called `liftA` in the applicative context)
> but instead of lifting a unary function `bar :: a -> b`{:hs} to the
> applicative context `liftA bar :: f a -> f b`{:hs} it lifts a binary function.
> With `liftA2`{:hs} we hence could have written:
>
> ```haskell
> (*>) = liftA2 (flip const)
> (<*) = liftA2 const
> ```
>
> **➢ Traversable (`traverse`):**
>
> In the above code, we also used the
> `traverse :: (a -> f b) -> [a] -> f [b]`{:hs}, which can be given the
> following model implementation:
>
> ```haskell
> traverse :: Applicative f => (a -> f b) -> [a] -> f [b]
> traverse _ [] = pure [] -- Do nothing for empty lists
> traverse foo (x:xs) = (:) <$> foo x <*> traverse foo xs
> ```
>
> which can be read as:
>
> 1. Apply `foo :: a -> f b`{:hs} on the first element of the list (i.e.
>    `x :: a`{:hs})
> 2. Map the prepend operation (i.e. `(:) :: b -> [b] -> [b]`) on it. Now we
>    have the operation "prepend `x`" in the applicative context.
> 3. We can apply it on the recursive result from
>    `transverse foo xs :: f [b]`{:hs}, which gives us a list contained in `f`.
>
> It turns out that `traverse` comes from a more general type class than just
> lists and can also be applied to more complicated objects such as trees (but
> that is a bit out of scope for this brief presentation).

### Custom Parse Order

While our approach sound very practical, we have to face the fact that typically
parsing is done top-to-bottom. So here we have to be quite hack-y to be able to
first parse the last line. To solve this problem, we need to directly manipulate
the offset (i.e the current position w.r.t. the original file, mostly used for
errors) and the input of the parser (i.e. the remaining text):

```haskell
{{#include ../../code/Day06.hs:withFooter}}
```

With this method, we are able to build the full input parser and get the input
via the `parseFile` method from [day 5](./Day05.md):

```haskell
{{#include ../../code/Day06.hs:input}}
```

## Solution

Once the input is parsed, solving the problem is simply a question of turning
the digit blocks into numbers and apply the operation on them:

```haskell
{{#include ../../code/Day06.hs:solution}}
```

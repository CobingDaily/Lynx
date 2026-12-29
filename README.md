# λynx
> Functional programming language inspired by OCaml and Racket
### Typechecking
> Bidirectional typechecking based on Jana Dunfield and Neel Krishnaswami, [*Bidirectional Typing*](https://doi.org/10.1145/3450952) (ACM Computing Surveys, 2021), supporting `Int`, `Float`, `Bool`, `Char`, `String`, `List T`, and `T1 -> T2`. Typechecking alternates between two modes: **synthesis** (`e => A`, where the type is an output determined from the expression) and **checking** (`e <= A`, where the type is an input and the expression is verified against it).
###### Synthesis, checking, and annotations
> Following the survey's Pfenning recipe (with the common relaxation that literals and `::` synthesize), unannotated functions (`x -> ...`) and `[]` only have checking rules, so they require either a type annotation (`(e : A)` switches from synthesis to checking) or an enclosing checking context (such as an argument to a typed function, where the expected type flows inward). `let rec` bindings also require an annotation so the bound name's type is in context before checking its definition.
```
>>> x -> x + 1
Error: Failure("cannot synthesize the type of (x -> (x + 1)), annotate it")

>>> (x -> x + 1 : Int -> Int) 5
6 : Int

>>> let apply : (Int -> Int) -> Int -> Int = f -> x -> f x in apply (x -> x + 1) 5
6 : Int
```
###### Lists (`[]`, `::`, `first`, `rest`)
> `[]` cannot synthesize a type on its own, so it needs an annotation or a checking context. Cons (`::`) relaxes the Pfenning recipe: it synthesizes the head's type `A`, checks the tail against `List A`, and synthesizes `List A`, so `1 :: []` typechecks without annotating `[]`. The list eliminations `first` and `rest` synthesize the type of their operand and require it to be `List A`.
```
>>> []
Error: Failure("cannot synthesize the type of [], annotate it")

>>> ([] : List Int)
[] : List Int

>>> 1 :: []
[1] : List Int

>>> 1 :: 2
Error: Failure("type mismatch: '2' has type Int, but type List Int is expected")

>>> first [1, 2, 3]
1 : Int

>>> rest [1, 2, 3]
[2, 3] : List Int

>>> first 42
Error: Failure("`first` is applied to 42, but it has type Int")

>>> rest "hi"
Error: Failure("`rest` is applied to \"hi\", but it has type String")
```
###### Eliminations and type mismatches
> Function application synthesizes the type of the function to verify it has type `A -> B` (and checks the argument against `A`), and operators synthesize the types of their operands. When checking a synthesizing expression against an expected type `A`, Lynx switches from checking to synthesis (`e => B`) and verifies `B = A` (subsumption with type equality). For example, `if` synthesizes a type from its `then` branch and checks the `else` branch against it.
```
>>> if (3 > 2) then 4 else 5.2
Error: Failure("type mismatch: '5.2' has type Float, but type Int is expected")

>>> 1 + "a"
Error: Failure("(1 : Int) and (\"a\" : String) are incompatible for addition")

>>> 5 1
Error: Failure("5 is applied to an argument, but it is not a function: its type is Int")
```
### Std Library
> Currently disabled: the prelude is broken because Lynx does not support type parameters yet, so polymorphic functions like `fold_right` and `map` cannot be typed.
```
>>> append_lists [1, 2, 3] [1, 2, 3]
[1, 2, 3, 1, 2, 3]
>>> append_lists [1, 2, 3] [1, 2, 3] |> reverse
[3, 2, 1, 3, 2, 1]
>>> append_lists [1, 2, 3] [1, 2, 3] |> reverse |> map (x -> x * x)
[9, 4, 1, 9, 4, 1]
>>> append_lists [1, 2, 3] [1, 2, 3] |> reverse |> map (x -> x * x) |> sum
28
```
### Functions
###### factorial
```
let rec factorial : Int -> Int = x ->
  if x <= 1 then 1
  else x * factorial (x-1)
in

factorial 5
```
> This will evaluate to: `120 : Int`
###### fibonacci
```
let rec fib : Int -> Int = n ->
  if n <= 0 then 0
  else if n == 1 then 1
  else if n == 2 then 1
  else fib (n-1) + fib (n-2)
in

fib 10
```
> This will evaluate to: `55 : Int`
### Higher Order Functions
```
let apply_thrice : (Int -> Int) -> Int -> Int = func -> arg ->
    func o func o func arg
in

apply_thrice (x -> x + 1) 2
```
> This will evaluate to: `5 : Int`
### Partial Applications
```
>>> ((x -> y -> ((x -> x*x : Int -> Int) x + (x -> x*x : Int -> Int) y) : Int -> Int -> Int) 3 4)
25 : Int

>>> ((x -> y -> x*x + y*y : Int -> Int -> Int) 3 4)
25 : Int

>>> ((x -> y -> x*x + y*y : Int -> Int -> Int) 3)
y -> ((x * x) + (y * y)) : Int -> Int
```
### Let and If Expressions:
```
>>> let a = "abc" in (a * 15)
"abcabcabcabcabcabcabcabcabcabcabcabcabcabcabc" : String

>>> 10 * (if true then 10 else 5)
100 : Int
```
### Boolean Logic:
```
>>> 1 == 1
true : Bool

>>> false == false
true : Bool

>>> "abc" == "a" + "b" + "c"
true : Bool
```
### Lists
```
>>> [1, 2, 3]
[1, 2, 3] : List Int

>>> rest [1, 2, 3]
[2, 3] : List Int

>>> first rest rest [1, 2, 3]
3 : Int

>>> (1 :: 2 :: []) == [1, 2]
true : Bool
```

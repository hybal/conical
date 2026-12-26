# Syntax Overview

> **Warning**
> This is a very in-depth overview of the _entire_ language (even the stuff that hasn't been implemented yet), it is **not** a tutorial.
> Mostly this is just a place for me to write down my ideas and plans for the language.
> In addition, everything in this document is subject to change at any time.

> **NOTE**
> Because the language is still **very** early in development, there is no standard library.
> As such, any references to standard library functions / identifiers or builtin identifiers are essentially placeholders

## Literals

Most common literals will be supported.

```conical
1234 // Normal integers
0b01101 // Binary
0XDEADbeef // Hexadecimal, case is ignored
0o01234567 // Octal
0.124543 // Floating Point
.123 // As long as there is one decimal point its a float
1. // This version may be removed for clarity reasons
0.1e23 // Scientific notation 
-1.0 // signs are of course supported, including +
+2
1_000_12 // all number literals support underscores as whitespace

'A' // character literal
'ᚹ' // Unicode is supported as well, note that character literals are polymorphic, meaning that their size is based on the data in them and the expected type (since they are just desugared to numbers).

"Hello, World!" // A utf-8 encoded string, since strings are arrays they can't be polymorphic like characters, so instead they are just utf-8.

.abc // a symbol, essentially just a named constant

```

## Variables

```conical
let a = 1; // an immutable variable
let mut b = 2; // a mutable variable
b += 1;
let a: i32 = 51; // variables can have optional types, otherwised its inferred
let a = "Hello"; // variables can be rebound, in which case the previous variable is no longer accessible
```

## Functions
Functions are declared as such:
```conical
fn add(a: i32, b: i32) i32 => {
    a + b
}
```
The return type can be left off for functions that don't return a value:
```conical
fn id(a: bool) => {

}
```
The body can be any expression, though if its anything other then a block it requires a semicolon (in the future semicolons may just be required in general, or this version may be removed).
```conical
fn add(a: i32, b: i32) i32 => a + b;
```
### Function Call

Function calls are pretty much standard, with a couple of additions.

```conical
add(1, 2) // -> 3
```

One such addition is that you can pass an argument by its name, which is also required to set default arguments:
```conical
add2(2) // -> 3
add2(.a = 4, 2) // -> 6
add2(.a = 4, .b = 3) // -> 7
```
## Blocks

A block is a section of executable code that is scoped together, meaning anything declared in the block is local to that block.
Blocks can also evaluate to a value, which is done by leaving off the semicolon on the last expression.

```conical
// functions require a block
fn main() {
    let a = 1;
    {
        let b = a + 4; // a is accessible since its a parent block
    }
    // b is no longer accessible here
    let c = {
        a * 4 + 12
    }; // c = 16
}
```
You can also return a value from a function using the block expression (hence why there wasn't a return keyword in the previous function examples)

## Control Flow

Various types of loops are supported, however normal if/else style conditionals are replaced by match expressions (this is part of a collection of experiments that are being attempted, and may be changed).

```conical
let mut c = 1;
while true { // while loops work like normal
    c += 1;
}

// for loops only work on iterators, if you need anything else use a while loop
for i in range(1, 10) { // range(1, 10) is an integer range from 1 to 10, meaning i will go through every value from 1 to 10 inclusive
    // do stuff
}

// Normal if-style branching is done by matching a boolean expression against true/false
match (5 > 10) {
    true => {
        //do something true
    },
    false => {
        //do something false
    },
}

```
Loops cannot yield values, and as such have the type unit

## Types

The common struct and enum syntaxes exist and can be used like:
```conical
let Vec2 = type struct {
    x: f32,
    y: f32
};

let Direction = type enum {
    .North,
    .South,
    .East,
    .West,
    Exact: u16,
};
```
However, these things are just syntax sugar.

> **NOTE**:
> enums may be removed in the future since it basically mimics the union syntax

In conical, all types are treated as sets, these sets describe the exact values a memory location with that type can hold.

For example, the most basic type is `unit` which represents a set with no values:
``` conical
let Unit = type .{};
```

A bit of a more interesting type is:
```conical
let u8 = type 0..255;
```
This is a type that can contain the integer values 0 to 255 inclusive.
The `..` syntax is the range operator, it is just a convenient way to do numeric ranges.
It is however recommended to use ranges whenever possible, as it makes it faster for the type system to do type checking. 
Exclusive ranges are also supported using a `!` on the side of the range, e.g. `type 0!..!255` is (0, 255) and `0..!255` is (0, 255].

You can also of course just use one number like so:
```conical
let One = type 1;
```
in which case there is only one possible value, 1.

```conical
let a: One = 2; // This will cause a type error.
```
You can use pretty much any non-compound literal value in a type, including characters.

You can also use *symbols* which are just identifiers, and are very similar to the traditional C enum variants.

Of course, just having single literals, or ranges, is not very useful. 
So conical also supports common set _operations_.

These are: union (`|`), cartesian product (`*`), difference (`-`), and intersection (`&`).

There are also comparison operations which are, subset (`<=`), strict subset (`<`), superset (`>=`), strict superset (`>`), equality (`==`), and set inclusion (`in`).

You can also embed compile time expressions into types by surrounding it in a block:
```conical
let u32 = type 0..!{math.powi(2, 32)-1};
let Pos = type x: u32 * y: u32;

```

## Union

A union is equivalent to the algebraic enum from before, just that it doesn't require labels for each of the variants (and is what the enum syntax desugars to).

## Product

A product is equivalent to a struct, however labels are optional.


## Difference and Intersection

A difference removes all values in one set from another, and intersection creates a new set with only the values that are in _both_ of the previous ones.


## Generics

Generics in conical are only allowed in functions.
Which means that to implement generic data types, you have to wrap them in a compile-time function.
This is commonly done with a lambda around the type expression.
```conical
let Option = \$T => type T | .null;
```

## Compile-time Execution

> **NOTE**
> The syntax for these features has not yet been finalized

Anything that requires knowledge of the results of certain expressions will automatically execute those expressions. For example, if you have an embedded block in a type expression and you use a variable in that expression, that variable will also be "lifted" into a compile-time context and executed.

The compile-time executor can do almost anything, however there are certain restrictions:
1. The majority of I/O operations are disallowed
2. External functions/values cannot be reliably executed, and as such are disallowed
3. Anything that depends on runtime-only values, will also be considered runtime-only and as such cannot be executed at compile-time (see [contexts](#contexts))

Another difference with compile-time execution is that integers are dynamic width and floats use a 512 bit base-10 format that is much more accurate for the most common arithmetic uses. When going from a comptime context to a runtime context/fixed width type, floats are rounded and converted to base-2, and integers are bounds checked (when required).

## Modules and Imports

Modules in conical are a bit different then other languages, specifically they are value-based rather then based on any kind of declaration modifier like `pub`.

Every file can optionally contain a single "module expression" with the form: `mod expr;`, the expression of the module is what the `import` builtin evaluates and returns.
If there is no module expression in a file it defaults to unit.
A common way to mimic common module functionality is to use an anonymous composite type literal:
```conical
mod .{
    .foo = foo,
};
fn foo() => {}
fn bar() => {}
```
Here, only `foo` is "public" as its included in the module expression, while `bar` is "private".

To import it (if the above was in a file called `example.cnl`):
```conical
let example = import("exampl.cnl");

fn main() => {
    example.foo();
    example.bar(); //Error: no such field `bar` in example
}
```


In the future there may also be some kind of `include` builtin that essentially constructs the module expression by treating every declaration as part of it (i.e. "publicly" including everything in that file).

# Semantics


## Memory Slots
<details>
<summary>This content is out-of-date but is kept for reference reasons</summary>

All data in Conical is internally represented using the concept of a _memory slot_.
A memory slot is an abstract location in memory that data is stored, it has 3 different attributes: value set, associated set, and a layout.

The value set is analogous to other languages' types.
It is the set of values that this slot can store.
It could in-theory be generalized to be the set of _bit-patterns_ that this slot can have, but the "types" of values is retained to help with correctness and to be able to pass them to the backend (as for example, different backends support different floating point representations).

The meta set is a compile-time only set of usage constraints. 
It can hold arbitrary values, however the compiler has some builtin values that it automatically adds to types as it does semantic analysis.
For example, the `mutable` builtin is added when a slot gets mutated in any way. 
The compiler then checks if the inferred meta set is a subset of the expected one. 
If it isn't it is a semantic error.

Some planned meta builtin categories are:

- mutable 
- alias 
- move
- thread-local 
- etc.

One thing that still needs to be researched is how to model more complex interactions.
For example, there is a difference between a slot not having any mutability information and being immutable. 
One has the possibility of mutation - given the right conditions - the other makes it exact.
While this could be fixed by adding an "immutable" builtin, it does not make sense for a set to have both `mutable` and `immutable` attributes, and the current system cannot handle this case without additional checks in the compiler (which defeats the point of having a separate meta set in the first place).

An option to fix this is by adding something like "production rules", where the programmer can specify the interactions between two attributes.
For example, for the previous mutability problem a fix would be something equivalent to: `mutable | immutable := ()` (or in set notation: `mutable ∪ immutable ⇒ ∅`).
One way to do this is to just have compile-time code that preforms the checks, however this could lead to non-termination.
Another would be to add support for actual production rules as part of the type, however this adds complexity and more syntax.
The best way would be to find an equation that solves all of the needed semantics while still allowing for additional complexity outside of the normal language semantics.

In-addition to usage rules, the set will also contain lifetime information.
How this will be done is still being worked on.

<details>
<summary>This content is out-of-date but is kept for reference reasons</summary>
The capability set is a set of plain values (mostly symbols) that represent what things can be done to a memory slot. 
This works because the compiler has a collection of builtin values that it uses internally.
For example, `builtin::write`, is checked for whenever assignment occurs (and as such is also inferred based on declaration).

Note that the capability set cannot be implicitly expanded, rather it can only be declared.
This prevents unintended functionality from creeping in.
</details>

The last attribute on memory slots is the set of functions that are associated with it.
This is a separate set to keep the meta-set distinct.
It also does not effect the value set, all of the functions are lifted to the global scope and all references to them are replaced with those functions.
This can also be used to add value declaration that is interned and static and associated with a type.
</details>

## Resource Management

Automatic resource management is done via a combination of multiple mechanisms enabled via usage attributes added via the `Type` builtin function. This function takes in a `type` and optional additional configuration. One of those fields in the config is `max_uses` (may not reflect the actual name), and tells the compiler the maximum number uses to allow for something marked with that type. A use is defined as any reference to a value, whether by a variable name or some other mechanism, _after_ construction. As such `a` in this example (and the literal itself): 
```conical
let a: Foo = .{ .x = 1, .y = 2 };
```
would have zero uses.

Another field is `min_uses` which is the opposite of `max_uses` in that it tells the compiler how many times a value _must_ be used. The full check then is `min_uses <= uses <= max_uses`. This allows for various common patterns, as well as unique ones. For example, setting `min_uses` to `0` (or keeping it as the default) and setting `max_uses` to `1` mimics the common pattern of "affine" types, and setting `min_uses` and `max_uses` to `1` is similar to linear types.

A common pattern in the standard library (eventually), is setting `min_uses` to `1` and `max_uses` to `.unlimited` (again not indicative of the actual name, its the default value of `max_uses` that indicates that there is no upper bound), this mimics a somewhat uncommon pattern called "relevant" types. What this means, in simpler terms, is that this value must be used at _least_ once, it can't just be constructed and ignored. 

Another mechanism is the "move" binding modifier. If a binding is marked as `move` it means that any variable names in the expression of that binding are "moved" into this one and can no longer be used afterwards. 

> **NOTE**:
> Its likely that 'move' will be moved to a combination of an operator / parameter modifier rather then a general binding modifier.

With these two mechanisms, a form of automatic resource management can be achieved.
```conical
let Allocator = type ... with 
    Type((type impl { fn free(self: &mut Self, move ref: []u8) => {} }, .{ .min_uses = 1 })
    * impl {
    fn new(self: &mut Self, size: usize) []u8 => {...}
};
```
walking through this example, we first have `let Allocator = type ...` which is declaring a variable `Allocator` and assigning it with a type `type ...`, 
we just use `...` to indicate left-out details, its not actual syntax. 
Next we have the `with` block, and a call to `Type`, the first argument seems a little complicated, but all its doing is creating a function `free` takes in a mutable reference to `Allocator` and a pointer, the main thing here to pay attention to is the `move` in front of `ref`, 
this means that whatever you pass into this function for `ref` will be moved into the function, 
and as such is no longer accessible outside that function. 
Lastly, the `.{ .min_uses = 1 }` means that the `free` function **must** be used at least once.

Afterwards, we use the product operator with another impl block to add another function `new` which again takes in a mutable reference to `Self` (or `Allocator` in this context),
and a `size` argument which represents the number of bytes that its to allocate.

An example of using this:
```conical
let mut alloc: Allocator = .{ ... };
let p = alloc.new(4);
```
here we have a mutable instance of `Allocator`, and we allocate the pointer `p` using it. 
However, this won't compile as it currently is, as `Allocator.free` still has the requirement that it must be used at least once. 
Thus:
```conical
let mut alloc: Allocator = .{ ... };
let p = alloc.new(4);
//... Use p
alloc.free(p);
```
Which satisfies the usage requirements. 
There is one more thing that the compiler is proving that isn't shown in this program, 
if we try to use `p` after the call to `alloc.free`:
```conical
let mut alloc: Allocator = .{ ... };
let p = alloc.new(4);
//... Use p
alloc.free(p);
foo(p);
```
It will no longer compile, 
this is because `free`'s `ref` parameter was marked as `move`, and as such `p` was moved into free.
However, we still try to access `p` after the call to `free`, which is invalid and the compiler gives us an error.

This is a somewhat different way of approaching memory management, 
one in which the compiler doesn't automatically assume what is "safe", 
but rather gives you the tools to define that for your project and forces you to uphold those guarantees.

## Contexts

> **NOTE**:
> Contexts are still being designed and will change

While type expressions, and their dependencies, are implicitly executed at compile time.
There is also the ability to explicitly designate something as a certain context.
There are two main builtin attributes that drive the context system (names subject to change) `@context` and `@reqctx`. 
`@context` is responsible for moving _into_ a new context - e.g. moving from a runtime context to a compile-time context. 
`@reqctx` is responsible for asserting that the _surrounding_ context matches an expected one. 

Custom contexts are created using the `Context` type in the core library, and contain various information including: 

- The allow (or deny) list of what _values_ can be used in this context (values here include types)

- Whether or not to evaluate the marked item (this requires that the context's allow list does not include anything not in comptime's)

- The _target_ for the item to be compiled to

    - Note that this may not actually be included, but if it is, it will be the mechanism to perform split-compilation

Everything defaults to the `runtime` context, except type expressions which default to `comptime`. 

There are still some things that need to be resolved/determined before this mechanism can be added:

- The rules for "subcontexts" or contexts in other contexts
- The rules for moving between contexts

This may also lead to a generalization of "code" itself. 
In that compiled artifacts could theoretically be first-class citizens. 
So, for example, a SPIR-V context could compile to SPIR-V and then return that compiled binary "blob" which then can be passed into a dispatcher that takes it in as "bytes".
This would take a lot of design work though, especially for how to design it in a way that doesn't completely break cacheability.


## Compiler Guarantees 

The way that the compiler guarantees that value sets are upheld is by making almost _everything_ happen via intrinsics.
All functional operators are de-sugared into associated function calls (operator overloading).
And, in those associated functions the actual operation is preformed via a call to a compiler intrinsic.
As such, the only locations that the contract could be violated are intrinsics (which the compiler controls) and externally linked functions.

There are exceptions to this, such as the (de)reference operators, but for most things there is no default functionality.

## Inference

> **NOTE**: 
> These are mostly ideas from here-on and are not likely to be implemented anytime soon

Two ideas for type inference is to either 1. Produce a "concrete" set and an "inferred" set, 
or 2. Never fully make a type concrete.
Where a concrete set represents _all_ of the possibilities that are allowed for a slot, 
and the inferred is all of the possibilities that are actually used for a particular instance.

If they are two separate sets, 
then they are in-general going to be equivalent. 
However, when things like associated functions come into play (or just labels of any kind) the concrete set will contain all of the possible associated values / labels that the inferred existing type has. 
Whereas, the inferred set will only contain the thing that was actually referenced. 
Of course, the inferred set would also need to contain anything else that the associated id also refers too, 
but generally that would be in associated functions and it makes sense to already have a dependency graph.

On the other hand, perhaps it would be better to not separate them. This will require more thought.

If this information is saved, it would allow for more optimizations, such as function specialization, 
as well as just better reasoning over the program - especially in things like conditionals.

Perhaps to make the inferred set even more useful, 
it should not just naively union every type it comes across, 
or alternatively there could be a separate set that represents the set of possible values for something at every point in a program. 
This wouldn't require all that much more computation, since it would just be the operator/function evaluation instead of just union.
This would narrow the possibilities even more, 
since for constant-initialized slots as long as it is only used with pure functions the exact value is always known at every point. 

## Dependent Variables

An interesting idea, though how useful it is remains to be seen, is to support a limited form of dependent typing. 
This would be achieved by allowing for a runtime value to be inserted into a type expression, and instead of trying to evaluate it or defer type checking to runtime, it can be internally treated as a kind of "superposition" of all of the values that value could be at runtime. 
The difference between this and normal typing is that the dependent value is tied to the runtime location it came from, 
and cannot be changed. 
This means that a value with a dependent type `a` can only be assigned to `a` or something derived from it. 
In code that would look like:

```conical
let a: 1..10 = ...;
let b: %a = a;
add(5, b);
```

Where b can _only_ be assigned to a. 
Assigning anything else to it, like `5`, would be a type error since `%a` is the _exact_ set `a` and has no subset relation with any other type.
Also notice that b can still be used like a normal value, it just can't be initialized to anything other than `a`.

This would be interesting, as it could allow for things like bounds checking at compile time even when the bounds are runtime only, 
and without requiring the programmer to manually add said checks. 

Another way to think about this is as a form of provenance encoding. `%a` refers to the provenance of `a` and restricts all values of that type to having the same provenance.

## Capability System

The goal of the capability system is to allow for checking at both compile-time and runtime whether a specific functionality is supported for the current target/context. 
Examples of compile-time capabilities are most OS-specific functions (e.g. files, network, etc.). 
An example of a runtime capability is what specific SIMD instructions that the current cpu supports (this is mostly relevant to x86). 
Either way we want to be able to require that the programmer to explicitly perform these checks, 
while still allowing the compiler to remove them and to do all of this without making it incredibly annoying to work with.

One of the ways to do this is by using dependent variables, 
this way certain checks are performed via calling functions that return data plus the dependent variable type. For example,

```conical
mod .{
    .check_capability = check_capability,
    .perform_action = perform_action,
};
let a = .{};
fn check_capability() bool * %a => {
    if (condition) {
        return .{true, a};
    } else (condition) {
        return .{false, a};
    }
}

fn perform_action(token: %a) => {
    //Do whatever
}
```

Walking through it, we first declare the variable `a` that is just a unit value (the actual value doesn't really matter it only matters that it comes from `a`), and then we have the function that actually checks for whatever functionality we want. 
This functions returns a product of `bool` and the dependent variable type `%a`, 
and internally the condition is checked, and we return true/false and `a`.

Then we have a function that performs some capability-filtered functionality, 
which takes in as a parameter the dependent value of a. 
This makes it so that it is impossible to call perform_action without first calling check_capability. 
It also makes it so that you really only have to perform the check once, 
and then just pass around the value returned by check_capability.

One limitation of this system, is that dependent variables cannot be mutable. 
As, that would violate the idea that %a represents the value of `a`, 
if `a` can just be changed then you would have to continuously regenerate the dependent variable.

Another property, though not really a limitation, is that every creation of a dependent variable must be unique, 
if you do `%a` in one place and then immediately again after that, those should still be incompatible
(this actually makes the analysis easier because you don't actually need to follow the provenance of every variable, you just have to generate a unique id and thread that through the types).





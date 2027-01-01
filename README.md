> [!NOTE]
> For a table of contents press the button with the three dashes in the upper right corner of this view
> 
> If you want to add or fix something in this document, send a pull request or file an issue.


# awesome-low-level-programming-languages

A curated list of **low level** programming languages primarily aimed at OS and game
programming.

**Excluded are languages relying on managed run-times, GC, JITs, green threads, etc.**
(For less exclusionary lists check [ChessMax](https://github.com/ChessMax/awesome-programming-languages) or
[Wikipedia](https://en.wikipedia.org/wiki/List_of_programming_languages).)

<!--
## Template

* main:
* repo:
* documentation:
* discussion:
* implementation-language:
* meta-programming:
* backends:
* major projects using the language
* syntax:
* highlights:

```
HELLO WORLD SNIPPET
```

```
FIBONACCI SNIPPET
```
-->

## ATS

* main: http://www.ats-lang.org/
* repo: https://github.com/ats-lang
* documentation:
  - http://ats-lang.sourceforge.net/DOCUMENT/INT2PROGINATS/HTML/book1.html
  - http://www.ats-lang.org/Documents.html
* discussion:
  - https://news.ycombinator.com/item?id=28214665
  - https://news.ycombinator.com/from?site=ats-lang.org
* implementation-language: ATS
* meta-programming: N/A
* backends: C
* major projects using the language: N/A
* syntax: functional style
* highlights:
  - proofs
  - dependent types
  - C code can be specified inline
* [pldb](https://pldb.pub/concepts/ats.html)

```
#include "share/atspre_staload.hats"
#include "share/atspre_staload_libats_ML.hats"

implement
main0() = println! ("Hello, world!")
```

```
fun fibc (n: int) : int = let
  fun loop(n: int, f0: int, f1: int): int =
    if n > 0 then loop(n-1, f1, f0+f1) else f0
  end of [loop]
in
  loop(n, 0, 1)
end // end of [fibc]
```

## Ada

* main:
  1. [Ada Information Clearing House](https://www.adaic.org)
  2. [Ada Conformity Assessment Authority](http://www.ada-auth.org)
  3. [Ada Language](https://ada-lang.io) (Community)
* repo: N/A
* documentation:
  - Reference Manuals:
    + [Ada 2022](http://www.ada-auth.org/standards/ada22.html) - Next
    + [Ada 2012](http://www.ada-auth.org/standards/ada12.html) - Current
    + [Ada 2005](https://www.adaic.org/ada-resources/standards/ada05)
    + [Ada 1995](https://www.adaic.org/ada-resources/standards/ada-95-documents)
    + [Ada 1983](https://www.adaic.org/ada-resources/standards/ada83) - First ISO standard
  - awesome-ada https://github.com/ohenley/awesome-ada
  - https://learn.adacore.com/
  - http://groups.umd.umich.edu/cis/course.des/cis400/ada/ada.html
* implementation-language: Ada, C
* meta-programming: generics
* error-handlig: exceptions
* backends: GCC (gnat), [LLVM](https://github.com/AdaCore/gnat-llvm), several commerical implementations
* major projects using the language: numerous
* syntax: begin/end, type to the right of identifier
* highlights:
  - type refinement
  - fixed point types
  - multitasking built in from the start
  - real-time constructs
  - hierarchical package system for separate compilation
  - design by contract
  - standard defined FFI for C, Fortran and COBOL
* [pldb](https://pldb.pub/concepts/ada.html)
```
with Ada.Text_IO;

procedure Hello_World is
begin
   Ada.Text_IO.Put_Line ("Hello World");
end Hello_World;
```

```
function fibonacci(n : in integer) return integer is
 f1, f2, fib : integer;
 begin
    f1 := 0;
    f2 := 1;
    for i in 1..n loop
       fib := f1 + f2;
       f1 := f2;
       f2 := fib;
    end loop;
    return fib;
 end fibonacci;
```
## Alumina

* main: https://docs.alumina-lang.net/
* repo: https://github.com/tibordp/alumina
* documentation:
  - https://docs.alumina-lang.net/
* discussion:
  - https://news.ycombinator.com/item?id=32702812
* implementation-language: Rust
* meta-programming: (hygienic) macros, (duck-typed) generics, opt-in dynamic dispatch polymorphism
* backends: compiles to C11 with GCC/Clang extensions
* major projects using the language: N/A
* syntax:  curly braces, type to the right of identifier
* highlights:
  - defer
  - uniform function call syntax
  - closures
  - block expressions
* [pldb](https://pldb.pub/concepts/alumina.html)

```
fn main() {
    println!("Hello, world!");
}

```

## Beef

* main: https://www.beeflang.org/
* repo: https://github.com/beefytech/Beef/
* documentation:
  - awesome-beef https://github.com/Jonathan-Racaud/awesome-beef
* discussion:
  - https://news.ycombinator.com/item?id=21991382
* implementation-language: C++
* meta-programming: generics
* backends: LLVM
* major projects using the language: N/A
* syntax: curly braces, type to the left of identifier
* highlights:
  - inspired by C#
  - co-designed with IDE
  - windows centric development
* [pldb](https://pldb.pub/concepts/beef.html)

```
using System;

namespace Hello
{
    class Program
    {
        static void Main()
        {
            Console.WriteLine("Hello, world!");
        }
    }
}
```

```
N/A
```

## Blood

* main: https://blood-lang.org/
* repo: https://github.com/anomalyco/blood
* documentation: https://blood-lang.org/docs
* discussion: https://github.com/anomalyco/blood/discussions
* implementation-language: Blood (self-hosting)
* meta-programming: comptime, generics, derive/attributes
* backends: native (LLVM), WebAssembly
* major projects using the language: N/A (pre-alpha)
* syntax: curly braces, type after identifier, `needs`/`fails` effect annotations
* highlights:
  - compile-time ownership checks without a garbage collector
  - typed effects and explicit capability grants
  - built-in property-based testing and verification (pkg/verify)
* [pldb](https://pldb.pub/concepts/blood.html)

```
fn main() {
    std.sys.Stdio.write_out("Hello, world!\n")
}
```

```
fn fib(n: u64) -> u64 {
    if n < 2 { n } else { fib(n - 1) + fib(n - 2) }
}
```

## C

* main: N/A
* repo: N/A
* documentation:
  - https://github.com/inputsh/awesome-c
  - https://github.com/uhub/awesome-c
* meta-programming: pre-processor
* error-handling: magic return values by covention
* backends: LLVM, gcc, numerous others
* major projects using the language: numerous
* syntax: curly braces, type to the left of identifier
* highlights:
  - ubiquitous
  - often used as a backend
  - no namespaces
  - array to pointer auto conversion
  - no defer (or RAII) mechanism
  - lots of undefined / implementation defined behavior
* [pldb](https://pldb.pub/concepts/c.html)

```
#include <stdio.h>

int main() {
  printf("Hello World!");
}
```

```
int fib(int n) {
    int a = 0;
    int b = 1;
    for (int i = 0; i < n; i++) {
       int c = a + b;
       a = b;
       b = c;
    }
    return a;
}
```


## C++
* repo:
* documentation:
  - standard https://isocpp.org/std/the-standard
  - reference https://en.cppreference.com/w/
  - awesome-cpp https://github.com/fffaraz/awesome-cpp
  - AwesomePerfCpp https://github.com/fenbf/AwesomePerfCpp
* meta-programming:
  - template meta programming
  - generics (types, functions)
  - comptime
  - macros
* backends: LLVM, gcc, numerous others
* major projects using the language: numerous
* syntax: curly braces, type to the left of identifier
* highlights:
  - large user base
  - several compilers
  - large language (evolving)
  - slow compiles
* [pldb](https://pldb.pub/concepts/cpp.html)

```
#include <iostream>

int main() {
  std::cout << "Hello World!" << std::endl;
}

```

```
int fib(int n) {
    int a = 0;
    int b = 1;
    for (int i = 0; i < n; i++) {
       const int c = a + b;
       a = b;
       b = c;
    }
    return a;
}
```

## C2

* main: http://www.c2lang.org/
* repo: https://github.com/c2lang/
* documentation:
  - http://c2lang.org/site/
* discussion:
  - https://news.ycombinator.com/from?site=c2lang.org
* implementation-language: C2 (self hosting)
* hello-world: http://www.c2lang.org/site/introduction/helloworld
* meta-programming: generics, N/A
* backends: C
* major projects using the language:
  - C2 (self hosting)
* syntax: curly braces, type to the left of identifier
* highlights:
  - modernized C
* [pldb](https://pldb.pub/concepts/c2.html)

```
module hello_world;

import stdio as io;

public fn i32 main(i32 argc, char** argv) {
    io.printf("Hello World!\n");
    return 0;
}
```

```
fn u32 fib(u32 n) {
    return n <= 2 ? 1 : fib(n - 1) +  fib(n - 2);
}
```

## C3

* main: https://c3-lang.org/
* repo: https://github.com/c3lang/c3c
* documentation:
  - https://c3-lang.org/faq/compare-languages/
* discussion:
  - https://news.ycombinator.com/item?id=27876570
* implementation-language: C
* hello-world: https://c3-lang.org/getting-started/hello-world/
* meta-programming: generics, semantic macros
* backends: LLVM
* major projects using the language: N/A
* syntax: curly braces, type to the left of identifier
* highlights:
  - evolution of C
  - contracts
* [pldb](https://pldb.pub/concepts/c3.html)

```
module hello_world;

import std::io;

fn void main()
{
    io::printn("Hello, World!");
}
```

```
fn int fib(int n) {
    int a = 0;
    int b = 1;
    for (int i = 0; i < n; i++) {
       int c = a + b;
       a = b;
       b = c;
    }
    return a;
}
```

## Carp

* main: https://github.com/carp-lang/Carp
* repo: https://github.com/carp-lang/Carp
* documentation:
  - language guide: https://github.com/carp-lang/Carp/blob/master/docs/LanguageGuide.md
* discussion:
  - https://news.ycombinator.com/item?id=28875051
  - https://news.ycombinator.com/item?id=20368969
* implementation-language: Haskell
* meta-programming: generics
* backends: N/A
* major projects using the language:
* syntax: Lisp like
* highlights:
  - repl
  - ownership tracking
* [pldb](https://pldb.pub/concepts/carp.html)

```
(println "hello world")
```

```
N/A
```

## Cone

* main: https://cone.jondgoodwin.com/
* repo: https://github.com/jondgoodwin/cone
* documentation:
  - reference: https://cone.jondgoodwin.com/coneref/index.html
* discussion:
  - https://news.ycombinator.com/item?id=19565824
* implementation-language: C
* meta-programming: macros, generics (types, function, modules)
* error-handling: execptions + special syntax for same line rethrowing/default values
* backends: LLVM
* major projects using the language:
* syntax: optionally indentation sensitive, type to the right of identifier
* highlights:
  - [Regions and Lifetimes](https://cone.jondgoodwin.com/memory.html)
  - [Permissions and Actors](https://cone.jondgoodwin.com/concurrency.html)
  - [Variants, Structural Traits & Delegated Inheritance](https://cone.jondgoodwin.com/types.html)
  - [<-, with, and match](https://cone.jondgoodwin.com/complexval.html)

```
import stdio

fn main():
  print <- "Hello world!"
```

```
fn fib(n i64) i64:
  mut prior i64 = 0
  mut result i64 = 1
  while n-- > 0:
    prior, result = result, prior + result
  result

```

## Crystal

* main: https://crystal-lang.org/
* repo: https://github.com/crystal-lang/crystal
* note: use garbage collection but it is possible to strip out runtime (see [Lilith Kernel](https://github.com/ffwff/lilith))
* documentation:
  - https://crystal-lang.org/reference/
* discussion:
  - https://news.ycombinator.com/from?site=kitlang.org
* implementation-language: Crystal
* meta-programming: [Sophisticated macro system](https://crystal-lang.org/reference/1.5/syntax_and_semantics/macros/)
* backends: LLVM
* major projects using the language: N/A
* syntax:
* highlights:
  - similar to ruby
* [pldb](https://pldb.pub/concepts/crystal.html)

```
puts "Hello World"
```

```
def fib(n)
  a = 0
  b = 1
  n.times do
    a += b
    a, b = b, a
  end
  a
end
```

## CSpydr

* main: https://github.com/Spydr06/CSpydr
* repo: https://github.com/Spydr06/CSpydr
* documentation: https://github.com/Spydr06/CSpydr/wiki
* implementation-language: C
* meta-programming: macros
* backends: x86_64 GNU Assembly, C (deprecated), LLVM (in progress)
* major projects using the language: CSpydr's standard library
* syntax: curly braces, type to the right of identifier with colon inbetween
* highlights:
  - namespaces
  - closures
  - automatic type inferrence
  - custom std lib
* [pldb](https://pldb.pub/concepts/cspydr.html)
```
import "std.csp";

fn main(): i32 {
    std::io::puts("Hello, World!");
    <- 0;
}
```

```
fn fib(n: i32): i32 {
    let a = 0;
    let b = 1;
    for 0 .. n {
        a + b |> (a = b, b = $);
    }
    <- a;
}
```

## D

* main: https://dlang.org/
* repo: https://github.com/dlang, https://github.com/ldc-developers/ldc, https://gdcproject.org/
* documentation:
  - spec https://dlang.org/spec/spec.html
  - overview https://dlang.org/comparison.html
* implementation-language: D
* meta-programming: generics
* backends: Custom (X86-64), LLVM, gcc
* major projects using the language: numerous
* syntax: curly braces, type to the left of identifier
* highlights:
  - large language
  - optional GC
* [pldb](https://pldb.pub/concepts/d.html)

```
import std.stdio;

void main() {
    writeln("Hello, World!");
}
```

```
N/A
```

## Fid

* main: https://fid-lang.org
* repo: https://github.com/pledgeandgrow/fid
* documentation:
  - https://github.com/pledgeandgrow/fid/blob/main/docs/reference/reference.md (language reference)
  - https://github.com/pledgeandgrow/fid/blob/main/docs/reference/quickstart.md (quickstart)
* discussion: N/A
* implementation-language: Fid (self-hosted: a 3-stage bootstrap checks that stage 2 and stage 3 emit identical C; a frozen Rust implementation remains as the bootstrap reference)
* meta-programming: `comptime` expressions, blocks and functions with reflection; generics with const parameters; no macros
* backends: own machine-code generators for Windows x64 (PE) and Linux x86-64/AArch64/RISC-V (static ELF) with no assembler, linker or C compiler; also C99, WASM/WASI and SPIR-V
* major projects using the language: the compiler itself
* syntax: Rust-like, types after names, bidirectional type inference
* memory management: ownership with compiler-inserted frees, no garbage collector; what the compiler cannot prove finished lives until exit. Regions with compile-time memory budgets; `Rc`/`Arc` for shared ownership
* highlights:
  - borrow checking with lifetimes usually inferred
  - capabilities on imports (`use m with { IO, FS }`) and transitive `sandbox { }` blocks
  - effects (`!IO`, `!Net`, `!{}` for pure) inferred across the call graph, with resumable handlers
  - checked annotations: `@crashfree`, `@gas(N)`, `@deterministic`, `@realtime`, `@constant_time` (checked on the machine code), `@secret`/`@tainted` information flow
  - one binary is the compiler, interpreter, test runner, fuzzer, formatter, linter, debugger, profiler and language server
  - cross-compiles with no external tools; emits DWARF/PDB debug info; bare metal (Multiboot, UEFI, Cortex-M)

```
fn main() {
    println("Hello World");
}
```

```
fn fib(n: i64) -> i64 {
    if n < 2 {
        return n;
    }
    return fib(n - 1) + fib(n - 2);
}

fn main() {
    println(int_to_str(fib(20)));
}
```

## Forth

* main: N/A
* repo: N/A
* documentation:
  - http://www.forth.org/
* implementation-language: C, assembler,
* meta-programming: N/A
* backends: Custom
* major projects using the language: N/A
* syntax: unique
* highlights:
 - concatenative programming style
 - many different flavors
 - very easy to implement
* [pldb](https://pldb.pub/concepts/forth.html)

```
: HELLO ."Hello World " ;

```

```
: FIB ( x -- y ) RECURSIVE
	DUP 2 > IF DUP  1- RECURSE
		   SWAP 2- RECURSE +  EXIT
	     ENDIF
	DROP 1 ;
```

## Hare

* main: https://harelang.org/
* repo: https://sr.ht/~sircmpwn/hare/
* documentation:
  - https://harelang.org/documentation/
* implementation-language: C
* error-handling: via tagged unions
* meta-programming: ???
* backends: QBE (restricted to 64bit: X86-64, AArch64)
* major projects using the language:
  - https://sr.ht/~sircmpwn/himitsu/
  - https://sr.ht/~sircmpwn/helios/
* syntax: curly braces, type to the right of identifier
* [pldb](https://pldb.pub/concepts/hare.html)

```
use fmt;

export fn main() void = {
    fmt::println("Hello, world!")!;
};
```

```
N/A
```

## Hylo 

(formerly: Val)
(Needs more work - pull requests welcome)

* main: https://www.hylo-lang.org
* repo: https://github.com/hylo-lang/hylo
* documentation: https://docs.hylo-lang.org/language-tour/
* discussion: https://news.ycombinator.com/item?id=31788527
* implementation-language: Swift
* meta-programming:
* backends:
* major projects using the language
* syntax: curly braces, type to the right of identifier
* highlights: value semantics

## Jai

* main: N/A
* repo: N/A
* documentation:
  - inofficial https://inductive.no/jai/
  - inofffical https://github.com/BSVino/JaiPrimer/blob/master/JaiPrimer.md
  - Jonathan Blow YT channel https://www.youtube.com/user/jblow888/videos
  - Community Library https://github.com/Jai-Community/Jai-Community-Library
* implementation-language: C++
* meta-programming: macros
* backends: LLVM (?), Custom
* major projects using the language: N/A
* syntax: N/A
* highlights:
  - compile time execution

```
N/A
```

```
N/A
```

## Kit

* main: https://www.kitlang.org/
* repo: https://github.com/kitlang/kit
* documentation:
* discussion:
  - https://news.ycombinator.com/from?site=kitlang.org
* implementation-language: Haskell
* meta-programming:
* backends: C
* major projects using the language: N/A
* syntax: curly braces, type to the left of identifier
* highlights:

```
function main() {
    printf("%s\n", "hello world!");
}
```

```
N/A
```


## Lateralus

* main: https://github.com/bad-antics/lateralus-lang
* repo: https://github.com/bad-antics/lateralus-lang
* implementation-language: Python, C
* meta-programming: decorators, compile-time evaluation
* backends: VM (register-based bytecode), C
* major projects using the language: N/A
* syntax: Rust/Swift inspired, curly brace, pipeline operators
* memory management: ownership model with borrow semantics
* highlights:
  - pipeline-native: first-class `|>` pipe operator for data flow
  - bare-metal OS support
  - custom assembly format (LTasm) with 80+ opcodes
  - full LSP with VS Code extension (14 providers)
  - async/await concurrency
  - pattern matching, module system, generics

```
module examples.hello

import io

pub fn main() {
    let nums = [1, 2, 3] |> map(fn(x) x * x)
    io.println("Hello from Lateralus!")
}

pub struct Point { x: float  y: float }

impl Point {
    pub fn new(x: float, y: float) -> Point {
        return Point { x: x, y: y }
    }
}
```

```
; Hello World in Lateralus Assembly
.section code
.global _start

_start:
    PUSH_STR   "Hello, World!"
    PRINTLN
    PUSH_IMM   0
    HALT
```
## Lobster

* main: http://aardappel.github.io/lobster/README_FIRST.html
* repo: https://github.com/aardappel/lobster
* discussion:
  - https://news.ycombinator.com/item?id=19567160
* implementation-language: C(++)
* meta-programming: generics, comptime evals
* backends: JIT (libtcc), C++
* major projects using the language: N/A
* syntax: python inspired, white space sensitive
* memory management: compile time reference counting, lifetime analysis, borrow checker, cycle detection at program exit.
* highlights:
  - (flow sensitive) type inference

```
print "hello world"
```

```
def fibonacci(n:int):
  var a = 0
  var b = 1
  for(n):
    let t = b
    b += a
    a = t
  return a
```

## Loment

* main: https://fujojtop.github.io/loment-site/
* repo: https://github.com/FujoJTOP/loment
* documentation:
  - manual https://github.com/FujoJTOP/loment/blob/main/docs/manual/index.md
  - language guide, self-contained and shipped inside the package: https://github.com/FujoJTOP/loment/blob/main/.claude/skills/loment/SKILL.md
  - wiki https://loment.fandom.com/
* discussion: https://discord.gg/rGw7NRNU
* implementation-language: Loment (the compiler driver self-hosts at run time; a Python reference implementation sits beside it until that finishes)
* meta-programming: compile-time `const`, generics, and a "form object" the build emits per unit and two independent validators check
* backends: LLVM IR, linked by the repository's own linker (`lomelf`) — no clang needed to build a program
* memory management: the program picks a reclamation tier with `choose` — compile-time promotion to the stack, definite-lifetime `free`, block epochs, or a mark-sweep collector (with an adaptive, generational variant). Default is explicit `alloc`/`free`.
* major projects using the language: N/A (the toolchain itself)
* syntax: Rust-flavored; the same program is also accepted with C, C++, Java, C#, Go or Python spelling
* highlights:
  - native x86-64: Linux ELF, Windows PE, or a freestanding object for bare metal
  - `sealed` by default — no runtime, no libc, no undefined symbols; a hello-world is an 8 KB static executable
  - every subsystem is a switch the program *states* (`sealed`/`hosted`, `std`/`no_std`, `runtime`/`no_runtime`, `vm`/`no_vm`, and the reclamation tier), set at most once in the root unit and recorded in the build
  - capability domains: `capability blk : disk[0..4]` declares a range, `guard blk(i);` checks the index — at compile time for a literal, otherwise at run time
  - installing and running needs no Python, no clang and no WSL; the package is native binaries plus the standard library

```
module hello

fn _start() {
    let s: str = "hello from Loment\n";
    syscall4(1, 1, str_ptr(s) as u64, str_len(s) as u64);
    syscall4(60, 0, 0, 0);
}
```

```
fn fib(n: u32) -> u32 {
    if n < 2 {
        return n;
    }
    return fib(n - 1) + fib(n - 2);
}

fn _start() {
    syscall4(60, fib(20) as u64, 0, 0);
}
```

## Mach

* main: https://machlang.org
* repo: https://github.com/briar-systems/mach
* documentation: https://machlang.org/docs/
* discussion:
  - https://news.ycombinator.com/item?id=48453666
  - https://discord.com/invite/dfWG9NhGj7
* implementation-language: Mach (self-hosted)
* meta-programming: generics, comptime (`$if` conditional compilation, comptime parameters, variadic packs, type reflection)
* backends: native x86_64, aarch64, riscv64 and SPIR-V code generators with its own ELF, Mach-O and COFF linker
* major projects using the language: the compiler itself, [hedge](https://github.com/briar-systems/hedge) (web server), [boom](https://github.com/briar-systems/boom) (game engine)
* syntax: C-like with curly braces, types after names, no type inference
* memory management: manual, allocators are explicit values
* highlights:
  - no hidden control flow: no exceptions, destructors or operator overloading
  - tagged unions with lexically guarded payload access
  - `fin` blocks for deferred cleanup
  - secret types (`^T`) checked for constant-time use
  - inline assembly and GPU shaders written in Mach
  - one toolchain builds, links, tests, formats, vendors dependencies and cross-compiles

```
use std.print;
use std.runtime;

#[symbol("main")]
fun main(argc: i64, argv: **u8) i64 {
    print.println("hello world");
    ret 0;
}
```

```
fun fibonacci(n: u64) u64 {
    var a: u64 = 0;
    var b: u64 = 1;
    var i: u64 = 0;
    for (i < n) {
        val t: u64 = b;
        b = a + b;
        a = t;
        i = i + 1;
    }
    ret a;
}
```

## Modula-2

* main: https://en.wikipedia.org/wiki/Modula-2
* repo:
  - Gnu Modula 2 Frontend (gm2) https://gcc.gnu.org/git/?p=gcc.git;a=shortlog;h=refs/heads/devel/modula-2
* documentation:
  - https://www.nongnu.org/gm2/homepage.html
  - https://freepages.modula2.org/
  - https://www.modula-2.net/
* implementation-language: C (gm2)
* meta-programming: None
* backends: gcc (gm2)
* major projects using the language: [Medos-2](https://en.wikipedia.org/wiki/Lilith_(computer)#Operating_system)
* syntax: begin/end, type to the right of identifier
* highlights:
  - Evolution of Pascal
  - Modules
  - Co-routines
* [pldb](https://pldb.pub/concepts/modula-2.html)

```
MODULE Hello;
FROM STextIO IMPORT WriteString;
BEGIN
  WriteString("Hello World!")
END Hello.
```

```
PROCEDURE fib(n : INTEGER) : INTEGER;
VAR
    a, b, c : INTEGER;
BEGIN
    a := 0;
    b := 1;

    WHILE n > 0 DO
        c := a + b;
        a := b;
        b := c;
        DEC(n)
    END;

    RETURN a
END fib;

```

## Nim

* main: https://nim-lang.org/
* repo:
  - https://github.com/nim-lang/Nim
* documentation:
  - https://nim-lang.org/documentation.html
* discussions:
  - https://news.ycombinator.com/item?id=24800161
  - https://news.ycombinator.com/item?id=27165366
  - https://news.ycombinator.com/item?id=28916172
* implementation-language: Nim (self hosting)
* error-handing: exceptions
* meta-programming: macros manipulating the AST, generics, templates
* backends: JS, C
* memory management: ARC
* major projects using the language:
  - Nim (self hosting)
  - https://github.com/dom96/jester
  - https://github.com/karaxnim/karax
  - https://github.com/planety/prologue
* syntax: python inspired, white space sensitive
* highlights:
  - c interop
  - async implemented as library
  - case insensitve identifiers
* [pldb](https://pldb.pub/concepts/nim.html)

```
echo "Hello World"
```

```
proc fib(n: uint64): uint64 =
    if n <= 1: return n
    return fib(n - 1) + fib(n - 2)
```

## Oberon

* main: http://www.projectoberon.com
* note:
  - Oberon DOES use garbage collection but it has been used to implememt an influential OS of the same name
    so we include here.
  - There are serveral flavors of Oberon (
      Oberon-2 (1992),
      [Obereon-7 (2007)](http://people.inf.ethz.ch/wirth/Oberon/Oberon07.Report.pdf),
      [Active Oberon](http://cas.inf.ethz.ch/projects/a2/repository/raw/trunk/LanguageReport/OberonLanguageReport.pdf),
      [Oberon+](https://github.com/oberon-lang) )
* repo:
  - Oberon+ https://github.com/oberon-lang/
* documentation:
  - http://www.projectoberon.com
* discussion:
  - https://news.ycombinator.com/item?id=21557057
* implementation-language: Oberon
* meta-programming: None
* backends: Custom
* major projects using the language: Oberon-OS
* syntax: begin/end, type to the right of identifier
* highlights:
  - evolution of Pascal and Modula-2
  - deliberate small language
* [pldb](https://pldb.pub/concepts/oberon.html)

```
MODULE Hello;
         IMPORT Oberon, Texts;
  VAR W: Texts.Writer;

  PROCEDURE World*;
  BEGIN
    Texts.WriteString(W, "Hello World!");
    Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf);
  END World;

BEGIN
  Texts.OpenWriter(W);
END Hello.
```

```
PROCEDURE fib(VAR n: INTEGER) : INTEGER;
  VAR
    a, b, c, i : INTEGER;
  BEGIN
    a := 0;
    b := 1;
    FOR i := 1 TO n DO
      c := a + b;
      a := b
      b := c
    END;
    RETURN a;
END fib;
```

## Odin

* main: https://odin-lang.org/
* repo: https://github.com/odin-lang/Odin
* documentation:
  - spec https://odin-lang.org/docs/spec/
  - https://www.youtube.com/channel/UCUSck1dOH7VKmG4lRW7tZXg
* discussion:
  - https://news.ycombinator.com/item?id=22199942
* implementation-language: C++
* meta-programming: generics
* error-handling: "go-style" via multiple return values
* backends: LLVM
* major projects using the language: [EmberGen](https://jangafx.com/software/embergen/)
* syntax: curly braces, type to the right of identifier
* highlights:
  - implcit context parameter
* [pldb](https://pldb.pub/concepts/odin.html)

```
package main

import "core:fmt"

main :: proc() {
  fmt.println("Hello World!")
}

```

```
fibonacci :: proc(n: int) -> int {
  switch {
  case n < 1:
    return 0
  case n == 1:
    return 1
  }
  return fibonacci(n-1) + fibonacci(n-2)
}

```

## Pascal (FreePascal)


* main: https://www.freepascal.org/
* repo: https://github.com/fpc
* documentation: https://www.freepascal.org/docs.html
* note: includes support for Delphi language extensions (classes, etc.)
* discussion:
  - https://news.ycombinator.com/from?site=freepascal.org
* implementation-language: Pascal
* meta-programming: generics
* backends: Custom(X86 (32+64), PowerPC (32+64), Sparc, ARM (32+64))
* major projects using the language
* syntax: begin/end, type to the right of identifier
* highlights:
* [pldb](https://pldb.pub/concepts/pascal.html)

```
program Hello;
begin
  writeln ('Hello, world.');
  readln;
end.
```

```
function fibonacci(const n: integer): integer;
var
  a, b, c, i: integer;
begin
  a := 0;
  b := 1;
  for i := 1 to n do
  begin
    c := a + b;
    a := b;
    b := c;
  end;
  fibonacci := a
end;
```

## Rattle

* main: https://github.com/anthropics/rattle
* repo: https://github.com/anthropics/rattle
* documentation:
  - https://github.com/anthropics/rattle/blob/main/rattle/docs/GUIDE.md
  - https://rattle-lang.org/ (community field guide, tutorial, and Rust/Lean/Verus comparison)
* implementation-language: Rust, Lean, Agda, and Rattle (self-hosted verified backend)
* meta-programming:
  - generics/traits
  - macros
* backends: native x86-64 Linux (verified optimizing backend)
* major projects using the language: N/A (unmaintained research preview; not security audited)
* syntax: Rust-like, curly braces, type to the right of identifier, `requires`/`ensures` contract clauses
* highlights:
  - end-to-end formal verification from source contracts down to x86-64 machine bytes
  - bundled AnTT dependent type theory proof assistant
  - memory safety by default via Rust-like ownership semantics
  - unmaintained research preview; x86-64 Linux only upstream
* [pldb](https://pldb.pub/concepts/rattle.html)

```
#[unconfined]
fn main() -> u8 {
    println!("Hello World!");
    0
}
```

```
fn fib(n: u64) -> u64 {
    let mut prev: u64 = 0;
    let mut curr: u64 = 1;
    let mut i: u64 = 0;
    while i < n {
        let next = prev + curr;
        prev = curr;
        curr = next;
        i = i + 1;
    }
    prev
}
```

## Rust

* main: https://www.rust-lang.org/
* repo: https://github.com/rust-lang
* documentation:
  - https://doc.rust-lang.org/book/
* implementation-language: Rust
* meta-programming:
  - hygienic macros
  - generics/traits
  - comptime
* backends: LLVM
* major projects using the language: numerous (including large parts of [Firefox](https://www.mozilla.org/en-US/firefox/new/))
* syntax: curly braces, type to the right of identifier
* highlights:
  - memory safety focus (ownership semantics)
  - immutable by default
  - bare metal programming via `no_std` environment
  - steep learning curve
  - large language
  - slow compiles
* [pldb](https://pldb.pub/concepts/rust.html)

```
fn main() {
    println!("Hello World!");
}
```

```
fn fib(n: u8) -> u64 {
  let mut prev: u64 = 0;
  let mut curr: u64 = 1;
  for _ in 1..n {
      let next = prev + curr;
      prev = curr;
      curr = next;
  }
  curr
}
```

## SEMAPRAX

* main: https://wavect.io/semaprax/
* repo: https://github.com/wavect/semaprax
* documentation:
  - https://github.com/wavect/semaprax/blob/main/docs/RFC-0001.md
  - https://github.com/wavect/semaprax/blob/main/docs/COMPLETION-MATRIX.md
* discussion:
  - https://news.ycombinator.com/item?id=49408521
* implementation-language: Rust
* meta-programming: bounded explicit generics
* error-handling: checked arithmetic statuses and bounded `Option`/`Result`
* backends: C11/Clang, WebAssembly Core
* major projects using the language: N/A (pre-alpha research project)
* syntax: curly braces, type to the right of identifier
* highlights:
  - deterministic, versioned semantic program graph
  - persistent identities for public declarations
  - revision-bound, replayable semantic patches
  - compile-time ownership and move checking on the admitted language subset
  - evidence-gated native and WebAssembly compiler lanes
* [pldb](https://pldb.pub/concepts/semaprax.html)

```
module examples.meaning;

@id("app.main")
fn main() -> i64
    ensures result == 42
{
    42
}
```

```
@id("math.fib")
fn fib(n: i64) -> i64
    requires n >= 0
{
    let mut remaining = n;
    let mut previous = 0;
    let mut current = 1;
    while remaining > 0 {
        let next = previous + current;
        previous = current;
        current = next;
        remaining = remaining - 1;
        remaining > 0
    }
    previous
}
```

## Scopes

* main: https://scopes.readthedocs.io/en/latest/
* repo: https://hg.sr.ht/~duangle/scopes
* documentation:
* discussion:
  - https://news.ycombinator.com/item?id=19830860
  - https://news.ycombinator.com/item?id=16603134
* implementation-language: C++
* meta-programming:
* backends: LLVM
* major projects using the language
* syntax: indentation sensitive
* highlights:
  - on-line compiler

```
print "hello world"

```

```
fn fib (n)
  loop (a b = 0 1)
    if (b < n)
      repeat b (a + b)
    else
      break b

```
## Swift

* main: https://swift.org/
* repo: https://github.com/SwiftLang
* documentation:
  - https://www.swift.org/documentation/
* discussion:
  - https://forums.swift.org
* implementation-language: C++ and Swift
* error-handling: dedicated syntax
* meta-programming:
  - generics
  - compile-time evaluation
  - macros
* backends: LLVM, clang, many others
* major projects using the language: most apps from Apple, server-side frameworks (Vapr, Hummingbird, SwiftNIO), and much more
* syntax: curly braces, type to the right of identifier and C/C++ like
* highlights:
  - open source
  - large user base (Apple ecosystem + beyond)
  - ARC (Automatic Reference Counting) for memory management
  - strong type inference
  - protocol-oriented programming
  - cross-platform (Apple platforms, Linux, Windows, embedded)
  - C, C++, Obj-C and Java interoperability

```swift
print("Hello, World!")
```

```
func fibbonacci(number: Int) -> Int {
	var a = 0
  	var b = 1
  	for _ in 0..<n {
    	let c = a + b
    	a = b
    	b = c
  	}
  	return a
}
```

## V

* main: https://vlang.io/
* repo: https://github.com/vlang
* documentation:
  - https://github.com/vlang/v/blob/master/doc/docs.md
* discussion:
  - https://news.ycombinator.com/from?site=vlang.io
* implementation-language: V
* error-handling: special case of optional types, dedicated syntax
* meta-programming: generics
* backends: C, LLVM
* major projects using the language: N/A
* syntax: curly braces, type to the right of identifier
* highlights:
  - go derived syntax
  - immutable by default
  - some confusion around memory-allocators and GC ("autofree")
* [pldb](https://pldb.pub/concepts/v.html)
```
fn main() {
  println('Hello, World!')
}
```

```
fn fn(n int) int {
  mut a := 0
  mut b := 1
  for _ in 0 .. n {
    c := a + b
    a = b
    b = c
  }
  return a
}
```

## Vale

* main: https://vale.dev/
* repo: https://github.com/ValeLang/Vale
* documentation:
  - introduction https://vale.dev/guide/introduction
  - https://www.reddit.com/r/vale/
* discussion:
  - https://news.ycombinator.com/item?id=16603134
  - https://news.ycombinator.com/from?site=vale.dev
* implementation-language: Vale, Scala
* meta-programming: generics
* backends: LLVM
* major projects using the language: N/A
* syntax: curly braces, type to the right of identifier
* highlights:
  - immutable by default
  - ownership semantics

```
fn main() export {
  println("Hello world!");
}
```

```
N/A
```

## Vexil

* main: https://l4rp7.github.io/vexil/
* repo: https://github.com/l4rp7/vexil
* documentation:
  - https://github.com/l4rp7/vexil/blob/main/README.md
  - https://github.com/l4rp7/vexil/blob/main/docs/THREAT_MODEL.md
* discussion:
  - https://github.com/l4rp7/vexil/discussions
* implementation-language: Rust (zero external crate dependencies)
* error-handling: typed error union (`T ! E`) with `?` propagation and `guard ... else fail`
* meta-programming: N/A
* backends: C11, WebAssembly/WASI
* major projects using the language:
  - https://github.com/l4rp7/verified-science-proofs
* syntax: curly braces, type to the right of identifier
* highlights:
  - compiles directly to C11 and WebAssembly/WASI with no GC or managed runtime
  - built-in `pre`/`post` contracts and `@[io]` algebraic effect annotations
  - integrated exact `BigInt` scientific verification kernel and tamper-evident preprint sealer

```
mod hello;

fn main() @[io] -> void {
    print("Hello, world!");
}
```

```
fn fib(n: int) -> int pre(n >= 0) post(result >= 0) {
    guard n > 1 else return n;
    mut a = 0;
    mut b = 1;
    mut i = 2;
    while i <= n {
        let next = a + b;
        a = b;
        b = next;
        i = i + 1;
    }
    return b;
}
```

## Vox

* main: https://github.com/MrSmith33/vox
* repo: https://github.com/MrSmith33/vox
* documentation: N/A
* discussion: N/A
* implementation-language: D
* meta-programming: generics
* backends: Custom (X86-64)
* major projects using the language: N/A
* syntax: curly braces, type to the left of identifier
* highlights:
  - AOT + JIT

```
enum u32 stdin  = 0;
enum u32 stdout = 1;
enum u32 stderr = 2;

@extern(syscall, 60)
void exit(i32 error_code);

@extern(syscall, 1)
void sys_write(u32 fd, u8* buf, u64 count);

void write(u32 fd, u8[] data) { sys_write(fd, data.ptr, data.length); }

void main(u8* lpCmdLine, i32 nShowCmd) {
	write(stdout, msg);
	exit(0);
}
```

```
N/A
```

## Zig

* main: https://ziglang.org
* repo: https://codeberg.org/ziglang/zig
* documentation:
  - https://ziglang.org/documentation/master/
* discussion:
  - https://news.ycombinator.com/item?id=25797025
  - https://news.ycombinator.com/item?id=28458713
  - https://news.ycombinator.com/item?id=27399876
  - https://news.ycombinator.com/from?site=ziglang.org
* implementation-language: C++, Zig
* meta-programming: comptime (including types)
* error-handling: compiler built-in type, dedicated syntax
* backends: LLVM, custom
* major projects using the language: [tigerbeetle](https://github.com/tigerbeetle/tigerbeetle) [bun](https://github.com/oven-sh/bun)
* syntax: curly braces, type to the right of identifier
* highlights:
  - small language
  - testing built into the language
  - variables must be declared via `const` (immutable) or `var` (mutable)
  - no invisible control-flow
  - defer/errdefer
* [pldb](https://pldb.pub/concepts/zig.html)

```
const std = @import("std");

pub fn main() !void {
    const stdout = std.io.getStdOut().writer();
    try stdout.print("Hello, {s}!\n", .{"world"});
}

```

```
fn fibonacci(n: u32) u32 {
   var a : u32 = 0;
   var b : u32 = 1;
   var i : u32 = 0
   while (i < n) : (i += 1) {
      const c : u32 = a + b;
      a = b;
      b = c;
   }
   return a;
}
```



# Not yet summarized (pull requests welcome):

### Austral

* main: https://github.com/austral/austral

### Cakelisp

* https://cakelisp.handmade.network/

### Carbon

* https://docs.carbon-lang.dev/
* https://github.com/carbon-language/carbon-lang

### eC

* https://ec-lang.org/

### Helix

* https://github.com/helixlang/helix-lang

### Inko

* https://inko-lang.org/

### Jiyu

* https://jiyu.handmade.network/

### LitaC

* https://github.com/tonysparks/litac-lang

### Modula-3

* https://en.wikipedia.org/wiki/Modula-3

### Move

* https://move-language.github.io/move/

### Myr

* https://myrlang.org/

### Neat

* https://neat-lang.github.io/

### Nelua

* https://nelua.io/

### Oak

* https://github.com/adam-mcdaniel/oakc/

### Ocen

* https://github.com/ocen-lang/ocen

### Seed7

* http://seed7.sourceforge.net/

### Silk

* https://github.com/AjayMT/silk

### Sparrow

https://github.com/Sparrow-lang/sparrow

### Terra

* https://terralang.org/

### Vala

* https://vala.dev/

# Express — Bug Report

Read-only audit of the whole interpreter: tokenizer/parser, Pascal frontend, compiler context and types, AST (`xpr.tree.pas`), bytecode emitter, interpreter runtime, JIT, FFI, imports and `system/*.xpr`. **No source files were changed.**

## How this was checked

- The current `main` (`0cfa66a`) was built from a copy of the repo (FPC 3.2.2, Win64), outside the working tree. `tests/runtests` **passes** (109 checks, exit 0). None of the bugs below are covered by the existing suite.
- A small probe runner was built against the same sources and used to run short scripts for each claim.
- Status legend:
  - **Repro**: reproduced by running a script; the observed output is shown.
  - **Code**: found by reading the code; the trigger is derived but was not executed.
- Paths are relative to `compiler/` unless they start with `system/`.

Severity: **High** = crash, hang, memory corruption or silently wrong result. **Med** = valid code rejected, leaks, or wrong in less common cases. **Low** = diagnostics, cosmetic, latent.

---

## Top 15 (fix these first)

| # | Area | Bug | Status |
|---|------|-----|--------|
| 1 | Tokenizer | A lone `!` hangs the tokenizer forever | Repro |
| 2 | Langdef | `and` binds looser than `or` | Repro |
| 3 | Scope | User record type names (`P`, `I`) shadow locals inside `system/internals.xpr` → compile errors in system code | Repro |
| 4 | Closures | A capturing lambda returned from a function crashes (AV) or hangs when called | Repro |
| 5 | Types | `5 + 'abc'` compiles and yields garbage (unsupported operators get the type `Unknown`, which is not nil) | Repro |
| 6 | Layout | Nested records are aligned to 1 byte (`SizeOf` 9 instead of 16, field at offset 1) | Repro |
| 7 | Runtime | Bounds check never rejects negative indexes, even under `{$rangechecks on}` | Repro |
| 8 | Intrinsics | `!=` on strings or arrays of different length returns `False` | Repro |
| 9 | Intrinsics | `Prev()` is registered under the name `Next` → `i.Next()` returns `i-1` | Repro |
| 10 | AST | `a := [a[1], a[0]]` gives `[2, 2]` (written into the destination while still reading it) | Repro |
| 11 | AST | for-in re-evaluates the collection expression on every iteration | Repro |
| 12 | Runtime | `sar` on Int16/UInt16 truncates to 8 bits (`1000 sar 2` = -6) | Repro |
| 13 | AST | `UInt8` compared with literal 300 → the literal is truncated to 44 | Repro |
| 14 | Emitter | Inlined functions containing `try`/`except` lose the rest of their body | Code |
| 15 | Imports | `DecodeDate`/`DecodeTime`/socket imports dereference `ref` params one level too far → writes through arbitrary addresses | Code |

---

## 1. Tokenizer — `xpr.tokenizer.pas`

### T1. A lone `!` is an infinite loop — High, Repro
- **Where:** `:770-773`. The `'!'` branch only advances on `!=`; the `else` is commented out, so `pos` never moves.
- **Repro:** `if !true then print 2` hangs until it is killed (it timed out after 10 s).

### T2. Unterminated string or comment is silently accepted — Med, Repro
- **Where:** `AddString` `:576-588` stops at `#0`, emits the token and steps past the terminator. `HandleComment` `{ }` and `(* *)` (`:590-653`) do the same.
- The Pascal tokenizer has the same problem (`extra/xpr.pascaltokenizer.pas:404`).
- **Repro:** `print 'unterminated` prints `unterminated`; `print 1 { comment` prints `1`. Neither raises an error.

### T3. Spaces are accepted inside number literals — Med, Repro
- **Where:** `AddNumber` `:534-551` accepts `#32` as a digit character.
- **Repro:** `var q := 1 2` → `12`. A missing comma in `[1 2, 3]` silently becomes `[12, 3]`.

### T4. `#` char literals — Low/Med, Repro
- **Where:** `AddChar` `:565-573`.
- **Repro:**
  - `#` alone raises `EConvertError: "" is an invalid integer` with no source position.
  - `#300` silently wraps to `','`.
  - `#$41` (hex) is unsupported. This also crashes the Pascal frontend.

### T5. Integer literal overflow has no position — Low, Repro
- **Repro:** `9223372036854775808` raises a bare `EConvertError` with no file or line.

### T6. Two adjacent expressions are accepted with no separator — Low, Repro
- **Where:** `ParseStatement` ends with `SkipTokens(SEPARATORS)` (`parser.pas:2766`) but never *requires* a separator.
- **Repro:**
  - `print q q` prints once; the second `q` becomes a separate, discarded expression statement.
  - Combined with T2/T3, `'it''s'` (Pascal-style escape) silently becomes `'it'` followed by a discarded `'s'`.

### T7. `in` / `not in` operators are unreachable — Med, Repro
- **Where:** `'in'` is registered twice (`:214`, `:258`). `TDictionary.Add` doesn't overwrite, so `in` is always `tkKW_IN`. The precedence map (`langdef:92`) only knows `tkIN`, and `tkKW_NOTIN` has no operator mapping.
- **Repro:** `print 2 in arr` → `SyntaxError: unexpected ... tkKW_IN`.

---

## 2. Language definition — `xpr.langdef.pas`, `xpr.types.pas`

### L1. `or` binds tighter than `and` — High, Repro
- **Where:** `langdef:51-52`: `tkAND` has `Prec:2`, `tkOR` has `Prec:3` (higher binds tighter).
- **Repro:**
  - `true or false and false` → `False` (expected `True`).
  - `false and false or true` → `False` (expected `True`).
- `tests/shortcircuit.xpr` happens to give the same result either way, so it doesn't catch this.

### L2. `%=`, `<<=`, `>>=` don't parse — Med, Repro
- **Where:** The tokenizer emits them, but they are missing from `BinPrecedence` (`langdef:38-45`). `types.pas:649-660` does not map SHL/SHR_ASGN to operators, and `AssignOps`/`CompoundOps` stop at `op_AsgnXOR`.
- **Repro:** `x %= 3` → `unexpected ... tkMOD_ASGN`; the same happens for `<<=` and `>>=`.

### L3. Operator-overload names are mapped to the wrong operators — Med, Code
- **Where:** `compilercontext.pas:485-486`. The logical `op_AND`/`op_OR` map to `__BND__`/`__BOR__`, while the bitwise `&`, `|`, `~` and `not` have no names.
- **Effect:** `&` and `|` can't be overloaded, and `a and b` looks for `__BND__`.

### L4. Precedence oddities — Low, Repro/Code
- `**` is left-associative: `2 ** 3 ** 2` = 64 (conventionally 512).
- `|`, `&` and `xor` share one level, so `a | b & c` parses as `(a | b) & c`.
- `ComparisonOps` (`types.pas:146`) accidentally includes `op_IN` because of enum ordering.

### L5. Signed vs unsigned comparison — Med, Repro
- **Repro:** `var neg: Int32 = -1; var one: UInt32 = 1; print neg < one` → `False`.
- This is C-style promotion. Pascal semantics (and most users) expect `True`.

---

## 3. Parser — `xpr.parser.pas`

### P1. `func`/`lambda` type declarations swallow the next newline — Med, Repro
- **Where:** `ParseAddType` turns on newline-insensitive mode (`:672`). Inside the `func`/`lambda` branch, the trailing `NextIf(tkCOLON)` and `NextIf(tkSEMI)` (`:884`, `:889`) skip the newline even when nothing matches. `ParseVardecl` then calls `ConsumeSeparator` (`:1647`), which fails on the next line's first token.
- **Repro:** `var fs: lambda(): Int`, `var fs: func()` and `var fs: array of lambda(): Int`, each followed by a statement → `Expected semicolon or newline but found tkKW_PRINT`. Using a `type` alias works around it.

### P2. `[]` and `[a..b]` leave the parser in "ignore newlines" mode — Med, Repro
- **Where:** `:1943` sets the mode; the early exits at `:1950-1975` return without resetting it.
- **Repro:** `var a := []` then `var b: Int` then `print b` → `Expected semicolon or newline but found tkKW_PRINT`.
- A following line that starts with `(` or `[` gets glued on as a call or index.

### P3. `switch` steals an outer `if`'s `else` — High, Repro
- **Where:** `:1073-1077` checks for `tkKW_ELSE` without comparing the column, unlike `ParseIf` (`:975`) and `ParseTry` (`:1324`).
- **Repro:**
  ```
  if a then          // a = false
    switch 1 of
      case 1:
        print 1
  else
    print 'else-of-if'
  print 'end'
  ```
  This prints only `end`. The `else` branch is silently lost.

### P4. `var x: T := v` (the syntax in the README) doesn't parse — Med, Repro
- **What happens:** A typed declaration only accepts `=`: `var a: Int64 = 7` works, but `var a: Int64 := 7` fails with `Expected semicolon or newline but found tkASGN` (`ParseVardecl` `:1645-1647`).
- **Inconsistency:** default parameters only accept `:=`; `b: Int = 10` fails.
- **README:** its "Pointers" and "Classes" examples use `:=` and don't compile.

### P5. `until`, ternary `if` and comprehension `where` need exactly one parenthesised group — Med, Repro/Code
- **Where:** `:1147-1149`, `:1923-1925`, `:2072-2074`.
- **Repro:** `until c >= 3` → `Expected tkLPARENTHESES`. Per the parser audit (not executed), `until (a > 0) and (b > 0)` stops after the first group.

### P6. Nested parentheses take exponential time to parse — Med, Code
- **Where:** `:2357-2369` with `ParseDestructureList` (`:1992-2009`). Each `(` is first tried as a destructure pattern, then re-parsed, so the work doubles per nesting level. The discarded nodes leak.

### P7. Other parser defects — Med/Low, Code
- **`var x: T` on the last line with no trailing newline:** fails, because `ConsumeSeparator` rejects EOF (`:350`, `:1647`).
- **Nested block-form `record` fields:** use the column of the end-of-line token as the indent, so no fields are ever read (`:812-816`).
- **`switch` case labels:** use `ParseAtom` (`:1056`), so `case -1:` and `case EColor.Red:` are rejected.
- **Compound assignment evaluates its target twice:** `Assign(Left, BinOp(Left, Right))` shares one node (`:2396-2399`), so `arr[next()] += 1` calls `next()` twice.
- **Type alias renames the shared built-in or class type:** `Typ.Name := Name` on a shared instance (`:1833`, `:1882`). After `type TMyInt = Int`, the built-in is named `TMyInt` everywhere.
- **Dead code:** the newline-separator branch in `ParseExpression` (`:2574-2582`) can never fire in insensitive mode.
- **Wrong source positions:** many nodes take the position of the *following* token (`ParseIf` `:998`, `ParseWhile` `:1114`, `ParseReturn` `:2122`, etc.), so errors point at the next line.
- **Not reproduced:** the parser audit's claim that an inline `else if ... then` loses its body. Running `else if b = 2 then` followed by an indented line behaved correctly.

---

## 4. Pascal frontend — `extra/xpr.pascalparser.pas`, `extra/xpr.pascaltokenizer.pas`, `system/pascal.xpr`

All `tests/pascal-*.pas` pass.

### Pascal semantics mismatches — Repro
- **Division:** `7 / 2` → `3`. Pascal `/` is real division (3.5).
- **String indexing:** `s[1]` on `'abc'` → `'b'`. Pascal strings are 1-based.
- **`WriteLn` output:**
  - `WriteLn('for ', n)` prints `for  6`: arguments are space-separated.
  - Chars are printed with quotes (`'A'`).
  - Per the code, `Write` also emits a newline, because both map to `tkKW_PRINT`.
- **Hex char literals:** `#$42` raises `EConvertError: ""` with no position.

### Pascal parser defects — Code
- **Procedural types:** `procedure(x: Integer)` requires `:`, and `of object` / `is nested` can never match because `of`/`is` are keywords (`:811`, `:863-864`).
- **`const` parameters:** `const s: string` fails (`:1378` uses `NextIfIdent('const')`, but `const` is a keyword). This is very common Pascal.
- **`on E: EMy do`** with a program-declared class stores a nil type → access violation at `tree.pas:6515` (`:1911` resolves the type at parse time).
- **`external` routines:** they parse the *next* block as their body, because `IsForward` is not set (`:317-326`).
- **`case` label ranges:** `1..5:` is unsupported (`:1819`).
- **`else` in an `except` handler:** not consumed (`:1919-1929`).
- **Missing keywords:**
  - `as` is not a keyword.
  - `uses X in 'x.pas'` never matches.
  - `initialization ... end.` fails (only `finalization` works).
- **Empty statements are rejected:** `while Step() do ;`, `if x then ;`.
- **Conditional directives:** `{$IF}`, `{$ELSEIF}` and `{$IFOPT}` are not handled while `{$ELSE}`/`{$ENDIF}` are, so both branches are emitted.
- **Adjacent string/char constants:** `'a'#13#10'b'` fails.
- **Format specifiers:** `WriteLn(x:0:2)` fails.
- **Enum values:** `= -1` calls `StrToInt64('-')` and crashes.

### `system/pascal.xpr`
- **`Swap<T>`:** declared `: string` but never assigns `Result`; it should have no return type. Low, Code.

---

## 5. Compiler context and types — `xpr.compilercontext.pas`, `xpr.vartypes.pas`, `xpr.types.pas`

### C1. User type names leak into system unit code — High, Repro
- **Effect:** Declaring a record type whose name matches (case-insensitively) a local variable in `system/internals.xpr` breaks compilation of the system code.
- **Repro:** `type P = record x: Int32` → `internals.xpr:39: Operation '+' is not compatible with ('P', 'Int64')` on `p += SizeOf(int)`. `type I = record ...` breaks `internals.xpr:61` in the same way.
- **Cause:** Type lookup wins over the local variable, and the user's types are visible while the internal helpers are compiled.
- **Impact:** Any program with a one-letter record type named after a helper local fails.

### C2. Unsupported operators type-check as `Unknown` instead of failing — High, Repro
- **Where:** `GetEvalRes` returns `xtUnknown`, and `ctx.GetType(xtUnknown)` finds the registered `Unknown` type (`:2927`), not nil. So `XTree_BinaryOp.ResType` (`tree.pas:7811`) neither tries an operator overload nor raises an error.
- **Contributing cause:** `CommonArithmeticCast` maps every pointer-like type (string, array, class) to `xtInt`.
- **Repro:** `var x := 5 + 'abc'; print x` → `103270669`.
- **Also (Code):** `rec = 5` type-checks as Bool, and `__ADD__(Int32, TVec)` overloads are never reached for `2 + v`.

### C3. Nested records are aligned to 1 byte — High, Repro
- **Where:** `XType.Alignment` is not virtual. `XType_Record.Alignment` hides it, but callers hold an `XType` reference (`vartypes.pas:83`, `:348`, `:419`; `compilercontext.pas:50`).
- **Repro:** `TOuter = record c: Int8; inner: TInner(a: Int64)` → `SizeOf = 9`, `inner` at offset 1 (expected 16 and 8).
- **Impact:** Breaks FFI layout and may cause unaligned access.

### C4. Overload resolution defects — Med/High
- **Spurious "Ambiguous call" hints (Repro):** the `Ambiguous` flag is never cleared when a strictly better candidate is found later (`:2640-2669`).
  - Every program with classes or managed locals prints dozens of `Hint: Ambiguous call to 'Collect'`, attributed to user source lines.
  - The comment says "newest wins", but on a tie the earlier candidate is kept.
- **Named arguments are scored by position (Repro):** they are passed to `Resolve` as `nil` wildcards (`tree.pas:4830-4835`), and `nil` is only accepted where the *positional* parameter has a default (`:2600-2608`).
  - Naming a required parameter always fails: `func dflt(a: Int; b: Int := 10)` with `dflt(a := 1, b := 5)` → `Cant resolve function`.
  - Named-argument types are never checked against overloads.
- **Classes and functions cost 0 against any class or pointer parameter (Code):** they are `XType_Pointer` with `ItemType = nil` (`:2378-2391`). The inheritance check is never reached, so `f(TBase)` vs `f(TOther)` can pick the wrong one.
- **Copy/paste typo (Code):** `:2369` reads `(FromType is XType_String) or (FromType is XType_String)`; one side should be `ToType`.
  - Effect: `^Char` → `String` costs 0, and `Char` → `String` is rejected.
- **Ref-parameter class compatibility scores the unsafe direction as preferred (Code):** `:2533-2539`. In practice `g(ref d: TDer)` called with a `TBase` was rejected, but with an unclear message ("Failed to invoke method through overload cast").

### C5. Type equality and assignability are too loose or asymmetric — Med/High, Code
- **Method/lambda return types are compared by object identity** (`vartypes.pas:799`, `:931`). An override with an anonymous return type such as `array of Int32` fails with "no method to override".
- **`XType_Pointer.Equals` is asymmetric** (`:560-569`): `^Int32 = array of Int32` but not the reverse. `Pointer` equals any class.
- **`CanAssign` accepts too much:**
  - `XType_Pointer`/`XType_Array.CanAssign` accept objects and functions, so `var a: array of Int32 := obj` compiles to a raw `MOV`.
  - `XType_String.CanAssign` accepts any pointer, including `UnicodeString` → `AnsiString`.
  - `XType_Numeric`/`Ordinal.CanAssign` accept pointers into Int8/Bool/Float.
- **Enum base type** never picks UInt32 or Int64 (`:1215-1219`), so values ≥ 2^31 are truncated.

### C6. Type rebuild and substitution lose information — Med/High, Code
- **`ResolveToFinalType`, records** (`:2782-2783`): `PseudoType.Name := XType_Record(PseudoType).Name` assigns the new object's empty name to itself. The rebuilt record also loses `packed`, and a lambda is downgraded to a plain record.
- **`ResolveToFinalType`, methods** (`:2806-2817`): drops `ParamDefaults`, `IsNested` and `NestingLevel`.
- **`SubstTypeParams`** (`:3473-3536`): has the same losses and no `XType_Pointer` case, so `^T` in a generic is never substituted.

### C7. Scope, imports and memory — Med, Code
- **Unit AST cache keys don't match:** `Get` uses `ResolvedPath` and `Add` uses `UnitPath` (`:757` vs `:781`). A double import of the same file and alias did not fail in a quick test, but the cache likely never hits.
- **`EmitScopeCleanupTo` re-finalizes variables from closed blocks** (`:1878-1899`). A `return` after an inner block can double-release strings or records.
- **`TDictionary.Copy` shares `XIntList` data arrays between snapshot contexts and the live one** (`:844`, `:868`). A later `Insert(...,0)` corrupts the snapshot's name lookup.
- **`SetMiniContext` leaks the truncated scope dictionaries** (`:860-871`).

### C8. Diagnostics — Low
- **`%` in the source line breaks error messages (Repro):** the message, which embeds the source line, goes through `Format` (`:2906`). `x := y % undefinedvar` prints `var x := y undefinedvarundefinedvar`, and other inputs can raise `EConvertError`.
- **`{$inline+}`/`{$inline-}` rejected (Code):** "Unknown inline setting", unlike the other directives (`:3013-3018`).
- **`GetInstr` drops a 5th argument (Code):** `:3378`.

---

## 6. AST / codegen — `xpr.tree.pas`, `xpr.typeintrinsics.pas`, `xpr.magicintrinsics.pas`

### A1. Escaping closures crash or hang — High, Repro
- **What:** A lambda that captures a local and is returned from its function keeps pointers into the dead frame.
- **Repro:** `func mk(): TF` with `var c := 0` and `var r := lambda(): Int` (doing `c += 1; return c`), then `return r`; at top level `var f := mk(); print f(), f()` → `Fatal: Access violation` in `internals.xpr:78` (`bcSTORE64`).
- **Variant:** `return lambda ...` directly, then calling `f()` three times, **hangs**.
- **Coverage:** no test covers escaping closures.

### A2. Top-level lambdas can't capture block-scoped variables — Med, Repro
- **Repro:** at script top level, `if true then` / `var gg := 8` / `var hh := lambda(): Int return gg` → `Identifier 'gg' is not defined`. The same code inside a function works.

### A3. Capture analysis misses node kinds — Med/High, Repro
- **Where:** `ScanFunctionCaptures` (`:9680-9951`) has no case for `XTree_InitializerList`, `XTree_TryFinally`, `XTree_ForTo`, `XTree_With`, `XTree_ListComp`, `XTree_NamedArg` or `XTree_Destructure`.
- **Repro:** a nested function doing `var r := [n]` → `This is bad, non-local var was not captured 'n'`.
- **Also:** `DeepList` is never de-duplicated.

### A4. List/record literal assigned to a variable it reads — High, Repro
- **Where:** `:8623-8633` passes the destination as `Dest`. `XTree_InitializerList.Compile` (`:2010-2062`) calls `SetLen` and then writes element by element.
- **Repro:** `var a := [1,2]; a := [a[1], a[0]]` → `[2, 2]` (expected `[2, 1]`).
- `a := [a[2]]` truncates first, giving a range error or garbage.

### A5. for-in and list comprehensions re-evaluate the collection — High, Repro
- **Where:** `XTree_ForIn` (`:7117-7167`) and `XTree_ListComp` (`:9111-9131`) index `Self.Collection` inside the loop.
- **Repro:** `for (var x in GL()) do pass` with a 3-element result prints `called` 3 times. The parser audit estimated N+1 from the code; 3 calls were observed here.
- **Risk:** if the body shrinks the collection, the cached `High` indexes out of range.

### A6. `!=` on arrays and strings is wrong when the lengths differ — High, Repro
- **Where:** `typeintrinsics.pas:1293` has `if self.Len() != Other.Len() then return False`; it should return `True`.
- **Repro:** `print 'ab' != 'abc'` → `False`.

### A7. `Prev()` is generated under the name `Next` — High, Repro
- **Where:** `typeintrinsics.pas:1841`.
- **Repro:** `var i := 5; print i.Prev(); print i.Next()` → `4`, `4`.

### A8. Integer literals are truncated against unsigned types — High, Repro
- **Where:** `XTree_Int.SetExpectedType` (`:1395`). `SmallestIntSize` only returns signed types, and those all sort below `xtUInt8`, so the range check always passes.
- **Repro:** `var b: UInt8 = 250; print b < 300` → `False` (300 becomes 44).
- **Also (Code):** `u: UInt32 := 5000000000` is stored truncated with no error.

### A9. Child class field initializers fail when the parent also has them — High, Repro
- **Where:** the synthesized `!init_defaults` is marked `virtual` but never `override` (`:2450-2457` vs `ExtendClassVMT` `:3364`).
- **Repro:** `type A = class var x: Int32 = 1` and `type B = class(A) var y: Int32 = 2` → `Method attempts to override virtual method implicitly`.

### A10. Default arguments on methods read the wrong slot — High, Repro
- **Where:** `:5134-5136` indexes `ParamDefaults[k]` without the `self` offset.
- **Repro:** `func Foo(a: Int; b: Int := 7)` in a class, then `o.Foo(1)` → `Required parameter 'b' not provided`.
- **Hidden behind this (Code):** `totalSlots` (`:5390`) counts source arguments, not the slots actually pushed. Because constructors are virtual, `Create(x: Int := 5)` called as `new T()` would read an argument as `self`.

### A11. Reference-counting bugs — High, Code
- **`Copy()` and `Slice()`** (`typeintrinsics.pas:1207-1237`) `memmove` managed elements without increasing their refcount. `b := a.Copy()` on strings then double-frees.
- **Empty `Slice`** takes `addr(result[0])` of a nil array.
- **If-expression and inferred list literals** with managed values are `MOV`ed into temporaries with no increment, then released twice. `var s := if True then 'a'+'b' else 'c'` is a use-after-free (`:2942-2967`, `:2032`).
- **Default parameter values** are stored with a raw `MOV` and the temporary is freed. `func f(s: String := 'a'+'b')` uses freed memory on `f()` (`:3560-3565`). There is also no type check, so `x: Int := 1.5` copies raw bits.
- **Unary `p^` of a managed type** doesn't set `IsBorrowedRef`, so the pointee is released early (`:7583-7595`).
- **Writing a string element has no copy-on-write:** `s[0] := #74` on a literal mutates the shared `StringTable` instance, and every later use of the literal (and every alias) sees it.
- **`continue` skips block-end finalization**, so `var s: String` declared in a loop body leaks one string per iteration (`:1106-1118`).

### A12. Type inference loses class, array, record and pointer types — High, Code
- **Where:** `XTree_IfExpr.ResType` (`:2905-2912`) and `XTree_InitializerList.ResType` (`:1956-1960`) use `GetType(CommonArithmeticCast(...))`.
- **Effects:**
  - `if c then objA else objB` crashes on `GetTempVar(nil)`.
  - `[[1,2],[3,4]]` becomes `array of nil`.
  - `if c then obj else nil` becomes Int64.

### A13. `is`, `as` and `raise` don't dereference reference operands — Med/High, Code
- **Where:** `XTree_TypeIs` (`:2826`, `:2840`), `XTree_DynCast` (`:2668`, `:2680`) and `XTree_Raise` (`:6442`).
- **Effect:** `self is TChild`, or the same check on a `ref` parameter, tests the slot's address.

### A14. Compiler crashes (access violations) on bad or edge input — Med, Code
- `XTree_Return.DelayedCompile` with a bare `return` (`:3087`, no nil check). `XTree_ExprList.DelayedCompile` (`:1132`) has the same problem.
- `new TRec()` on a record or unknown type: the cast is unchecked (`:2567-2577`).
- `var p: Pointer; p[0] := 1` (`:5903`, no nil `ItemType` guard).
- The `default(obj)` magic-intrinsic singleton is re-entered for classes with two or more fields, and its context is nil'd (`magicintrinsics.pas:175-189`).

### A15. Other codegen defects — Med/Low, Code
- **For-to loops over a type's full range never end:** `for b := 0 to 255` on a `UInt8`, or `downto 0` on an unsigned. The end expression is also evaluated before the start (`:6951-6976`).
- **`print` evaluates string arguments after the others:** `print GetStr(), GetInt()` calls `GetInt` first (`:8783-8816`).
- **List-comprehension loop variable leaks** into the enclosing scope without storage, and the range start is evaluated twice (`:8896`, `:8949`, `:9051`).
- **`'abc%'.Format(1)` reads past the end of the string** (`typeintrinsics.pas:1632-1643`).
- **`XTree_GenericFunction.CopyMethod` drops `ArgDefaults` and `CallingConvention`** (`:4154-4168`), so generic functions can't have defaults.
- **Exception safety and latent issues:**
  - `inherited` flips the shared `ClassMethod` flag without a `finally` (`:5556`).
  - `XTree_Case.Copy` copies labels shallowly (`:9541`).
  - `NodeArray` copies only one element (`:873`, unused).
- **Not reproduced:** the tree audit's claim that `break` inside `try/except` leaves a stale try frame. A `while` loop with `try break except` followed by `raise` / `except on E` was caught correctly.

---

## 7. Bytecode emitter — `xpr.bytecodeemitter.pas`

All Code. The inlining issues only apply with `@inline` or `{$inline on}`.

### E1. `try`/`except` inside an inlined function truncates its body — High
- **Where:** `Clone` `:1336-1355`. Every `icIncTry` becomes `icERROR`, and everything from the user's handler to the end of the body is marked `icERROR`, including the return jump.

### E2. `PUSHREF` arguments are rewritten wrongly when inlined — High
- **Where:** `:1582-1597`.
  - `POPH` + `PUSHREF` becomes `ADDR`, which yields a pointer to the pointer.
  - `POP` + `PUSHREF` becomes `MOV`, which copies the pointer bits instead of the value.
- **Trigger:** an inlined `inc(ref x)` called with a `ref` parameter corrupts memory.

### E3. `Sweep` never re-patches `bcJNIL` — Med, latent
- **Where:** `:958-964`. If `Fuse` removes an instruction inside a `JNIL` span, the jump lands off target. `JNIL` is emitted by the finalize/collect paths.

### E4. Out-of-bounds reads — Med
- **Where:** `:1293-1295` reads `Settings.Data[fl]` before the bounds check, and `:138` runs `for j := 0 to nArgs` (one past the end).

---

## 8. Interpreter runtime — `xpr.interpreter.pas`, `includes/*.inc`

### R1. Bounds check misses negative indexes; strings are off by one — High, Repro
- **Where:** `:844` only tests `Index > High`. The JIT copy uses a signed `jle` (`jitcode_emitjit.inc:514-515`).
- **Repro:** with `{$rangechecks on}`, `arr[-1] := 5` on a 3-element array → accepted. It writes over the array header (refcount/high).
- **Also (Code):** strings use `Length` as `High`, so `s[Len]` passes. A `UInt64` index ≥ 2^63 passes as a negative number.
- **Note:** range checks are off by default, so *every* out-of-bounds write is silent by default.

### R2. `sar` on Int16/UInt16 truncates to 8 bits — High, Repro
- **Where:** `interpreter.functions.inc:84-87`. `SarShortInt` and `SarSmallInt` are swapped.
- **Repro:** `var a: Int16 = 1000; print a sar 2` → `-6` (expected 250).

### R3. Range exception refcount — High, Code (not reproduced)
- **Where:** `BoundsCheck` (`:826`, `:846`) assigns `CurrentException` from the global template without an `IncRef` and without releasing the old value. `TranslateNativeException` does take a reference.
- A loop that caught two range errors printed both correctly, so the claimed use-after-free was not observed. The refcount imbalance is still visible in the code.

### R4. No stack-overflow protection — High, Code
- **Where:** `bcNEWFRAME` (`:2015-2021`) never compares against `MAX_RECURSION_DEPTH` (`:33`) or the stack size.
- **Stack sizes:** 4 MB main, 64 KB threads, 64 KB FFI closures.
- **Effect:** deep recursion writes past the end of the dynamic array, corrupting the heap.

### R5. Soft stop becomes an ordinary exception after one unwind — High, Code
- **Where:** `Run` resets `RunCode := VM_RUNNING` on every re-entry (`:1318`). `RunSafe` re-enters it after each try-frame jump.
- **Effect:** a host soft stop turns into a catchable exception with no exception object.
- **Related:** the `bcSUPER` merge loop (`:1863-1870`) never checks `RunCode`, so tight loops made only of super-instructions ignore stop requests.

### R6. Exception bookkeeping — Med, Code
- **A native error raised while another exception is pending is reported as the old one** (`:1208-1210`): `except x := 1 div 0` re-raises E1 instead of division by zero.
- **The fatal path over-releases the borrowed `NativeException`** (`:1247`).
- **Threads:**
  - A thread inherits `CurrentException` without a reference (`:411`).
  - Unhandled exceptions in threads are silently swallowed.
  - The thread interpreter is never freed.

### R7. Thread argument transfer — Med/High, Code
- **Where:** `TransferArgsFromInterp` (`:691-697`).
- **Problems:**
  - Copies 8 bytes per argument, so records larger than 8 bytes are truncated.
  - Captures are passed as copies, so the thread's writes are lost.
  - Managed arguments get no `IncRef`.
  - Writes directly into a capacity-32 `ArgStack`, which can overflow.

### R8. `TExpress.Call` / `CallFunction` — Med, Code
- **Where:** `:1085-1105`.
- **Problems:**
  - Uses `Run`, not `RunSafe`, with no stack reset and no sentinel frame.
  - Its result is discarded (`express.pas:434`).
- **Effect:** script exceptions are dropped and try frames leak. After a failed run, stale `CallStack` frames send `RET` into old code.

### R9. Interpreter MOV/STORE with Bool/Char → Double is a no-op — Med, Code
- **Where:** `HandleMOV`/`HandleSTORE` (`:857-896`) only handle Int8–UInt16 sources.
- **Effect:** `var d: Double := 'A'` leaves `d = 0`; the JIT path gives 65.

---

## 9. JIT — `includes/interpreter.jitcode*.inc`, `backends/JIT_x64*.pas`

All Code. These only apply with `@jit` / `{$jit ...}`.

### J1. `SUB` and shifts are wrong when the destination register equals the right operand — High
- **Where:** `jitcode_emitjit.inc:275-290` and `:416-445` have no `DestIsB` handling; `ADD`, `MUL`, `AND`, `OR` and `XOR` do.
- **Effect:** `x := n - x` gives 0.

### J2. Integer ops always run at 64-bit width — High
- **Where:** `JIT_x64.pas:564-603`, `:737`.
- **Effect:** 8/16/32-bit results held in registers are never truncated, so overflow, `shr`, `shl 32` and sign-extension results differ from the interpreter. Untruncated Int32 indexes can also produce wrong addresses.

### J3. Float comparisons ignore NaN — High
- **Where:** `:705-725` use `UCOMISD` without a parity check.
- **Effect:** `NaN = NaN` and `NaN < 1.0` are `True` under the JIT.

### J4. A generic `bcSTORE` inside a super block is a 0-byte snippet — Med/High
- **Where:** `jitcode.inc:55` admits `bcSTORE`, but `lbSTORE` is empty in the `super.*.inc` files.
- **Effect:** the store is skipped and the block's last instruction runs a second time.

### J5. `UInt64` → float is converted as signed — Med
- **Effect:** `18446744073709551615` becomes `-1.0`.

### J6. Division by zero in JIT code kills the process on Win64 — Med
- **Cause:** JIT code is never registered with `RtlAddFunctionTable`, so SEH can't unwind through it.

### J7. Leaks — Med
- **Where:** `FreeJIT` frees only `bcSUPER` blocks, never `bcJIT` traces.
- **Unix:** `fpmunmap(ptr, 0)` always fails with EINVAL, so nothing is ever unmapped.
- **Re-runs:** `TExpress.Run`, `SetupVM` and `ClearCompilation` overwrite the interpreter and emitter without freeing them, and re-JIT each time.

### J8. Compile-time range warnings — Low
- `FindFree` returns `EXMMReg(255)` outside the enum (`JIT_x64.pas:889`).
- `r8..r11 = EReg(8..11)` lie outside `EReg = (rax..rdi)` (`JIT_x64_ffi.pas:57-60`).
- FPC flags both as range errors.

---

## 10. FFI — `ffi/xpr.ffi.pas`

All Code.

- **Freed interpreter left as FFI context (High):** `RunSafe` always sets the global FFI context (`interpreter.pas:1173`). After a thread finishes, its freed interpreter stays as the context (`ffi.pas:215-222`), so the next callback creation is a use-after-free. It is also a data race between threads.
- **`JitDirectBinder` ignores the JIT's bail-out code (Med):** `:992`. A range-check failure returns a partial result silently.
- **`ExpressCallbackBinder` uses `Run`, not `RunSafe` (Med):** `:567-622`. Script exceptions are ignored, and native errors unwind through libffi frames.
- **Both binders always build the frame at `Data[0]` (Med):** recursive or concurrent callbacks overwrite each other.

---

## 11. Imports and system library — `imports/xpr.inc.import.system.inc`, `system/*.xpr`

### I1. `ref` parameters dereferenced one level too far — High, Code
- **Where:** `_DecodeDate` (`:103-105`), `_DecodeTime` (`:113-116`), `_fpAccept` (`:620`), `_fpRecvFrom` (`:642`), `_fpGetSockOpt` (`:691`).
- **Cause:** they use `PInt64(Pointer(Params^[n]^))^`, treating the variable's value as a pointer. It should be `PInt64(Params^[n])^`.
- **Effect:** `DecodeDate(Now(), y, m, d)` writes to address `y`.

### I2. `_fpSelect` is a stub — Med, Code
- **Where:** `:695-706`. It returns an uninitialised `Result`.

### I3. `TThread.Suspend` logic is inverted — High, Code (confirmed by reading)
- **Where:** `system/threading.xpr:41-44` only suspends when `FSuspended` is *already* true.

### I4. `__array_setlength` with a negative length disposes the array header — Med, Code
- **Where:** `system/internals.xpr:57-60`. The dispose loop starts at `NewLen` (negative), so `SetLen(-1)` on a managed array disposes header memory.

### I5. Class `DecRef` frees without finalizing managed fields — Med, Code
- **Where:** `interpreter.pas:555-559`. For example, an exception's `Message` string leaks.

### I6. Small import issues — Low, Code
- `_GetFileSize` opens files read/write, so it returns -1 for read-only files.
- `_GetThreadID` truncates `pthread_t` to 32 bits on Unix.

---

## 12. Documentation and test gaps

- **README:** uses `var x: Int32 := 42` and `var pet: TAnimal := new TCat(...)`, which don't parse (see P4).
- **Test suite gaps.** `tests/run_tests.xpr` only imports 8 of the ~70 test files, and `test_thread` is commented out. Nothing covers:
  - escaping closures
  - `and`/`or` precedence
  - compound shift/mod assignment
  - nested records
  - named arguments on required parameters
  - unsigned comparisons
  - negative indexes
- **Suggested regression tests:** each "Repro" item above is a ready-made test case.

## Checked and found OK

- **Merge sort** (`xpr.inc.import.sort.inc`): correct and stable.
- **Super-instruction files:** the LC, CL and LL variants are identical after normalisation.
- **`div` / `%`:** truncated semantics, consistent across all tiers.
- **Exceptions:** try/except/finally nesting, re-raise inside an except block, and `return` inside `finally` all behave correctly.
- **`tests/pascal-*.pas`:** all pass.

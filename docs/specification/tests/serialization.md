<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.serialization

Generated from the kernel test module `hydra.core.test.serialization` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/serialization.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.ast as ast
import hydra.core.lib.math as math
import hydra.core.model as model
import hydra.core.serialization as serialization
import hydra.core.testing as testing
```

## serialization

### associativity

#### right-associative operator

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      arrowOp
      (serialization.ifx arrowOp (serialization.cst "a") (serialization.cst "b"))
      (serialization.ifx arrowOp (serialization.cst "c") (serialization.cst "d"))))
expected: "(a -> b) -> c -> d"
```

### case statements

#### simple case statement

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      ast.Op{
        symbol = ast.Symbol{"of"},
        padding = ast.Padding{left = ast.Ws{space}, right = ast.Ws{breakAndIndent = "  "}},
        precedence = ast.Precedence{0:int32},
        associativity = ast.Associativity{`none`}}
      (serialization.spaceSep
        [serialization.cst "case", serialization.ifx gtOp (serialization.cst "x") (serialization.num 42:int32)])
      (serialization.newlineSep
        [
          serialization.ifx caseOp (serialization.cst "False") (serialization.cst "Big"),
          serialization.ifx caseOp (serialization.cst "True") (serialization.cst "Small")])))
expected: "case x > 42 of\n  False -> Big\n  True -> Small"
```

#### nested case statement

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      ast.Op{
        symbol = ast.Symbol{"of"},
        padding = ast.Padding{left = ast.Ws{space}, right = ast.Ws{breakAndIndent = "  "}},
        precedence = ast.Precedence{0:int32},
        associativity = ast.Associativity{`none`}}
      (serialization.spaceSep
        [serialization.cst "case", serialization.ifx gtOp (serialization.cst "x") (serialization.num 42:int32)])
      (serialization.newlineSep
        [
          serialization.ifx
            caseOp
            (serialization.cst "True")
            (serialization.ifx
              ast.Op{
                symbol = ast.Symbol{"of"},
                padding = ast.Padding{left = ast.Ws{space}, right = ast.Ws{breakAndIndent = "  "}},
                precedence = ast.Precedence{0:int32},
                associativity = ast.Associativity{`none`}}
              (serialization.spaceSep
                [serialization.cst "case", serialization.ifx gtOp (serialization.cst "x") (serialization.num 100:int32)])
              (serialization.newlineSep
                [
                  serialization.ifx caseOp (serialization.cst "True") (serialization.cst "ReallyBig"),
                  serialization.ifx caseOp (serialization.cst "False") (serialization.cst "Big")])),
          serialization.ifx caseOp (serialization.cst "False") (serialization.cst "Small")])))
expected: "case x > 42 of\n  True -> case x > 100 of\n    True -> ReallyBig\n    False -> Big\n  False -> Small"
```

### lambdas

#### simple lambda

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      lambdaOp
      (serialization.cst "\\x y")
      (serialization.ifx plusOp (serialization.cst "x") (serialization.cst "y"))))
expected: "\\x y -> x + y"
```

### lists

#### empty list

```
actual: serialization.printExpr (serialization.parenthesize (serialization.bracketList serialization.inlineStyle []⟨ast.Expr⟩))
expected: "[]"
```

#### simple non-empty list

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.bracketList
      serialization.inlineStyle
      [serialization.num 1:int32, serialization.num 2:int32, serialization.num 3:int32]))
expected: "[1, 2, 3]"
```

#### nested list

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.bracketList
      serialization.inlineStyle
      [
        serialization.bracketList serialization.inlineStyle [serialization.num 1:int32, serialization.num 3:int32],
        serialization.num 2:int32]))
expected: "[[1, 3], 2]"
```

#### list with parenthesized expression inside

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.bracketList
      serialization.inlineStyle
      [
        serialization.bracketList
          serialization.inlineStyle
          [
            serialization.num 1:int32,
            serialization.ifx
              multOp
              (serialization.ifx plusOp (serialization.num 2:int32) (serialization.num 3:int32))
              (serialization.ifx plusOp (serialization.num 1:int32) (serialization.num 10:int32))],
        serialization.num 2:int32]))
expected: "[[1, (2 + 3) * (1 + 10)], 2]"
```

### precedence

#### operators with different precedence - no parens needed

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      plusOp
      (serialization.ifx multOp (serialization.num 2:int32) (serialization.num 3:int32))
      (serialization.ifx multOp (serialization.num 1:int32) (serialization.num 10:int32))))
expected: "2 * 3 + 1 * 10"
```

#### operators with different precedence - parens needed

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      multOp
      (serialization.ifx plusOp (serialization.num 2:int32) (serialization.num 3:int32))
      (serialization.ifx plusOp (serialization.num 1:int32) (serialization.num 10:int32))))
expected: "(2 + 3) * (1 + 10)"
```

#### associative operator left nesting

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      multOp
      (serialization.cst "x")
      (serialization.ifx multOp (serialization.cst "y") (serialization.cst "z"))))
expected: "x * y * z"
```

#### associative operator right nesting

```
actual: serialization.printExpr
  (serialization.parenthesize
    (serialization.ifx
      multOp
      (serialization.ifx multOp (serialization.cst "x") (serialization.cst "y"))
      (serialization.cst "z")))
expected: "x * y * z"
```

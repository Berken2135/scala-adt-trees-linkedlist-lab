cat > README.md <<'EOF'
# Scala ADTs, Trees & LinkedList (Lab05)

A small Scala 3 practice project showcasing:
- **Algebraic Data Types (ADT)** with `sealed trait` + `case object`
- **Tree ADTs** (IntTree and generic Tree[A])
- Tree utilities: `sum`, `maxDepth`, `isBalanced`, `transformTree`
- A custom **immutable LinkedList ADT** with classic FP operations:
  `length`, `map`, `reverse`, `filter`, `toList`, `contains`, `zipWith`

## Tech
- Scala 3
- Pattern matching
- Recursion & tail recursion

## How to run
If you are using IntelliJ:
- Open the project and run the `main` methods in:
    - `Lab05Ex1`, `Lab05Ex2`, `Lab05Ex3`, `Lab05Ex4`

From terminal (if you have scala-cli):
```bash
scala-cli run .
```
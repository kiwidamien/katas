# AOC 2026

## Daily setup

Add 
```
executable day${DAY}
    import:           shared-deps
    main-is:          Day${DAY}.hs
    build-depends:    aoc
    hs-source-dirs:   app
```
to the top-level `aco2026.cabal` file, and create `src/Day${DAY}.hs`

## Running

```bash
cabal run day${DAY}
```

## Debugging

1. To enter an interactive REPL session, use `cabal repl day${DAY}`
2. During the REPL session, type `:r` to reload the current session
# chez-diff

The differences between two sequences, for Chez Scheme 10.4.1: Myers' O(ND) algorithm ("An O(ND) difference algorithm and its variations", 1986), which finds a shortest edit script. It compares vectors, so it serves lines of text, tokens or any other items. The library is `(sequence-diff)`.

```scheme
(import (chezscheme) (sequence-diff))

(vector-diff '#("a\n" "b\n" "c\n") '#("a\n" "B\n" "c\n" "d\n") string=?)
;; (#<hunk 1-2 1-2> #<hunk 3-3 3-4>)
```

| Form | What it does |
|---|---|
| `(vector-diff old new [same? [limit]])` | the hunks that turn the vector `old` into `new`, in order: a list, empty when they are the same. Items are compared with `same?`, `equal?` by default. Past `limit` steps of work (`default-work-limit`, 4,000,000; `#f` for none) it gives up and returns one hunk, from the first difference to the last |
| `hunk-old-start`, `hunk-old-end`, `hunk-new-start`, `hunk-new-end` | a hunk replaces `old`'s items from `old-start` up to `old-end` with `new`'s from `new-start` up to `new-end`; one of the two ranges may be empty |
| `hunk?`, `default-work-limit` | |

Hunks never touch: at least one kept item lies between two of them on each side. Applied last first, each leaves the indexes of the ones before it valid. Items common to both ends are matched before the search starts, so an edit at one place in a long sequence costs little. The search keeps each step's frontier, so its memory grows with the square of the number of edits; the limit bounds both its time and its memory. For long texts, compare each line by a number given to each distinct line, with `fx=`.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`. Programs import `(sequence-diff)` with `--libdirs /path/to/chez-diff/src::/path/to/chez-diff/build/obj/src`. `CAP` prefixes every build and test process.

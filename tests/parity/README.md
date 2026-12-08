# Comparing versions

`check_suite.py` runs the test decks in `tests/FVSxx` on two versions of FVS
and compares everything they write. It needs Python 3.12 or later, GNU Fortran,
a GNU C compiler, GNU Make, the `sqlite3` command and Git. Run it from the
repository root:

```sh
# Did my change alter results? Compares the working tree with HEAD.
python3 -B tests/parity/check_suite.py --cache-dir /private/tmp/mfvs-suite

# Where does mFVS differ from upstream F77?
python3 -B tests/parity/check_suite.py --cache-dir /private/tmp/mfvs-suite --reference upstream
```

| Option | Use |
|---|---|
| `--reference REV` | Any mFVS or upstream commit, or `upstream` (default HEAD) |
| `--candidate REV` | The same choices (default the working tree) |
| `--variants ie sn` | Only these variants |
| `--cmake` | Build the candidate with CMake. Add options with `--cmake-arg=ARG` |
| `--workers N`, `--jobs N` | Variants run at once, and compiler processes for each |

`upstream` is `UPSTREAM` in `check_suite.py`, the last upstream commit whose
changes mFVS has ported. Builds and results stay in the cache directory, and
later runs reuse them.

## Porting upstream changes

1. Fetch them, then list what changed since the last port:

   ```sh
   git fetch upstream
   git -C volume/NVEL fetch upstream
   git diff --stat 5d725206 upstream/main
   ```

2. See which results the changes affect in F77:

   ```sh
   python3 -B tests/parity/check_suite.py --cache-dir /private/tmp/mfvs-suite --reference upstream --candidate upstream/main
   ```

3. Port the changes. The header of a merged file such as `vbase/cubrds.f90`
   lists the upstream files it came from.
4. Compare mFVS with HEAD. The results that change should be those from step 2.
5. Compare mFVS with F77 before and after the port, using `--reference upstream`
   and then `--reference upstream/main`. The port should add no new differences.
6. Set `UPSTREAM` to the commit you ported, and update the commit in step 1.

## Differences from F77

mFVS does not match F77 exactly, because it repairs defects that upstream FVS
still has. [FOUND_BUGS.md](../../FOUND_BUGS.md) describes each one.

On 8 December 2026, every variant differed from `5d725206` in some files:

- **U.S. variants:** the `.sum` files match except in SO (bug 177) and WS
  (bug 35 and other growth repairs). Listings differ in all 22, mostly because
  F77 loses fire reports after a restart. F77 also prints a soil-heating report
  for every fire, and leaves an empty `FVS_Data.db` after a restart.
- **BC and ON:** F77 stops while reading the keyword file, so nothing can be
  compared.

## What is compared

- The files produced, program exit codes, all text, and every database table and
  row must match exactly. Only run dates, times, versions and case IDs are masked.
- Both versions run the same decks. They are the reference's if it is
  upstream FVS, because some mFVS decks crash F77, and otherwise the candidate's.
- Restart files are compared byte for byte, but only between mFVS versions.
  F77's have another layout, and they differ even between F77 versions with the
  same results.
- A crash on either side is always reported.
- The disposable F77 copy gets two changes. BC and ON get the source files that
  their lists lack, so that they link. Real squares are written `X**2` rather
  than `X**2.`, as in mFVS, because the two can round differently.

## Windows

Use Rtools 4.5's GNU toolchain. Put
`C:\rtools45\x86_64-w64-mingw32.static.posix\bin` and `C:\rtools45\usr\bin` on
`PATH`, and use a cache directory under your temporary folder. For `--cmake`,
install a current CMake (`pip install cmake`) and pass
`"--cmake-arg=-GMSYS Makefiles"`.

## Earlier tools

The other checks used during the modernization were removed in December 2026.
Their last versions are at `d5744975`, for example
`git show d5744975:tests/parity/check_restarts.py`.

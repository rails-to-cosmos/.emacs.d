# Distributing the CSV index guest

Open the README example in Emacs with wasm-runtime 0.7 or later and
`csv-index.wat` installed beside `csv-wasm.el`. The two data rows and
the header yield a count of three and two columns. The slice at offset
two returns the row for New York, including its embedded newline.

`csv-wasm-open` passes the sibling WAT path to `wasm-load`. The runtime
assembles it in memory and instantiates the guest. Emacs keeps the UTF-8
snapshot and feeds it to the guest in chunks. The guest stores row
offsets and column types. A slice asks the guest for boundaries and
decodes those bytes from the snapshot. `csv-wasm-close` releases the guest
and the snapshot. [Emacs wrapper](../../csv-wasm.el)

If the installed guest is missing or invalid, opening the index signals
an error. The optional table-view adapter uses its eager Lisp path when
opening the index fails. Restore the supplied WAT and reopen or reload
the view to try indexing again.

To change the guest, edit `src/index.c` and run `make refresh-wat` with
the documented tool versions. The build compiles a temporary binary and
converts it to text. Once both steps succeed, it replaces the shipped
WAT with a rename in the same directory. If compilation or conversion
fails, the previous artifact remains available. If a directory occupies
the artifact path, refresh fails and preserves it. Clear the path before
retrying. Subsequent index opens read the refreshed guest.
[C source](../../src/index.c) · [Build rules](../../Makefile)

Run `make check-wat` before distributing the edited package. It builds
in temporary storage and exits with an error if the supplied WAT is
missing or differs by even one byte. A successful refresh followed by
a successful check confirms the artifact matches the current source
and build settings. `make check` exercises the installed text guest in
Emacs using the runtime alone. [Package tests](../../test/csv-wasm-test.el)

On Apple Silicon macOS with wasm-runtime 0.7, the median first-page
time for the 10,000-row plain fixture went from 6.031 ms with the binary
guest to 6.315 ms with WAT after runtime warmup. The benchmark measures
batch rendering from in-memory text and excludes GUI redisplay.
[Benchmark and format comparison](../perf/open.org)

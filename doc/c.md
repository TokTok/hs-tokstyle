# C-based linters (`check-c`)

There are currently 20 linters implemented.

## `-Wbool-conversion`

Checks for implicit conversions to bool.

## `-Wborrow-check`

Checks for borrow-checker violations in C code.

This linter implements a Rust-like borrow checker for C. It tracks ownership,
moves, and borrows of pointers marked with `__attribute__((owned))`.

It also makes conservative assumptions about un-annotated functions to ensure
soundness: it assumes the return value of a function borrows from all its
non-owned pointer arguments.

## `-Wbuffer-size`

Checks for local byte buffers whose size can wrap around and that are then
accessed past that size, by indexing or by a call that reads or writes them,
such as `memcpy` or a function that accesses its buffer argument up to another
argument.

**Reason:** `const uint16_t size = length + HEADER_SIZE;` truncates to a small
value when `length` is close to 65536, and copying `length` bytes into a
buffer of that size writes past its end. Compute sizes in a type that can hold
them, and limit them before making the buffer.

## `-Wcallback-data`

Checks that the context pointer passed to a callback matches the expected type inferred from the callback's first argument.

## `-Wcallback-discipline`

Ensures callback discipline is followed.

Callback and userdata fields should only be mutated within registry
functions (functions that simply assign a parameter to a callback field).
Registry functions themselves must remain simple and side-effect free.

## `-Wcallback-params`

Checks that the parameter names of a callback match its definition.

## `-Wcast`

Checks for disallowed casts between incompatible types.

## `-Wconversion`

Checks for disallowed implicit conversions.

## `-Winterfaces`

Checks that function tables are stored with the object they take.

A table of functions is a struct with only function pointers in it. If all
calls through a table pass the same object first, the two make an interface.
An interface is a struct with two fields for the table and the object:
`struct Foo { const Foo_Funcs *funcs; void *self; };`. The object field has
the same name as the first parameter of the functions.

**Reason:** code can't pass a table with the wrong object. All interfaces
look the same.

## `-Wmemcpy`

Checks compatibility of dst and src in memcpy/memcmp.

## `-Wmemset`

Checks for memset calls on types that contain pointers.

## `-Wmemzero`

Checks that a local wiped with `crypto_memzero` on some paths through a
function is wiped on every path that returns after writing it.

Also checks that the output of a function that reads no input, such as a key
generator, is wiped by all callers if any caller wipes it. Outputs that some
caller returns, and locals that are never read, are not checked.

**Reason:** a wipe says the local holds a secret, such as a key or a
password. An early return that skips the wipe, often on an error path,
leaves that secret on the stack.

## `-Wsilent-free`

Checks that an object is passed to a callback before it is freed, if
callbacks take pointers to its struct and the struct has a `void *` member
pointing back to the object's owner. A function may still free an object it
allocated itself or that its caller passed to it.

**Reason:** the owner may keep a pointer to the object. When the object is
freed without a callback telling the owner, as on an error path, the owner's
pointer dangles, and its next use is a use after free.

## `-Wsize-arg`

Checks that the size argument passed to a function matches the array size of the preceding argument.

## `-Wsizeof`

Checks for `sizeof(buf)` where `buf` is a pointer instead of an array.

## `-Wsizeof-target`

Checks that a `sizeof` passed as a size is the size of a buffer in the same call.

In a call such as `crypto_memzero(key, sizeof(other_key))`, the size must be
of `key` (or `*key` when it's a pointer). For `memcpy`, either buffer will do.

**Reason:** two buffers often have the same size by chance, such as public
and secret keys, so the wrong `sizeof` works until one of them changes.

## `-Wstrict-typedef`

Implements strict typedef checking.

This linter ensures that logically distinct types (represented by different
typedefs) are not accidentally mixed, even if they have the same underlying
representation. This is particularly useful for identifiers, indices, and
role-based types.

## `-Wtruncation`

Checks that an integer parameter of a function a client can call, which can
be any value, is only stored in a narrower variable or passed as a narrower
parameter without a cast if the conditions that guard it leave values that
fit. Also checks that a sum or a product that doesn't fit in a narrower
variable isn't stored in it without a cast and compared after, by the function
itself or by one like `min` that compares a parameter and returns it.

**Reason:** a `size_t` length passed as a `uint16_t` drops its top bits, so a
length check after that passes for a length of 65539 as if it were 3. E.g.
65550 seconds stored in a `uint16_t` and then limited to an hour are 14
seconds.

## `-Wvoid-call`

Checks that the first statement of a function with a `void*` parameter casts it to a specific type.

## `-Wwraparound`

Checks for integer arithmetic that wraps around where it is used as an index:
compared to an index reduced with `%` or `&`, reduced with `%` by a size that
doesn't divide the type's range, or used to index an array it can be past the
end of. Also checks for the difference of two 16-bit values that wraps around
at 32 bits because integer promotion computes it in `int`, and for such a
difference compared in `int`, where it is negative instead of wrapping around.

The checks follow values through locals and fields, take the conditions that
guard them into account, and know which values the program stores in struct
fields, returns from functions, and passes to static functions.

**Reason:** in a ring buffer of size `N`, `(uint16_t)(start - 1)` wraps to
65535 when `start` is 0, not to `N - 1`. Comparing it to `id % N` then never
matches. Use `(start + N - 1) % N` instead.

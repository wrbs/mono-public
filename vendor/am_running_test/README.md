# am_running_test

This is a library which exports a single boolean, `am_running_test`, which is `true` if
the current process is running within a test. The boolean is reexported at the top-level
by `core`, but this library is broken out so that libraries which do not also depend on
`core` can use it.

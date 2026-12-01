# Defective project fixtures for static analysis

Keep three project pairs in tests/fixtures, with defective inputs and
corrected placeholders. Put package R sources, roxygen examples and unit
blocks, and vignette chunks in separate files. Mark findings with stable
IDs and record their intended interpretation in a CSV manifest. Include
valid lookalikes to distinguish syntax and scope from plain text matching.

Copy the supplied standalone files byte-for-byte into a local source
fixture. Analysis fixtures deliberately omit the transitive standalone
dependency and exercise repository and lockfile handling. Lockfiles are
synthetic test inputs. Fixture creation performs no imports or restore.

The fixture set defines intended behavior independently of existing
analyzers. Corrected output and executable analyzer assertions remain future
work because the output contract is still being designed.

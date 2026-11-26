# Design query decisions

Require explicit names for renv repositories. Validate those names after
collecting the dots so named splicing still works.

Keep snapshot formatting in the RStudio addin and make the generator
internal. Preserve assignment operators by default and enable conversion
with the option named in the feedback.

Keep fenced block replacement as documented internal behavior. Retain
`doc_formals()` as a deprecated wrapper and call its formatter directly
from the roclet. Missing formals return an empty string, while a declared
`NULL` default remains documented.

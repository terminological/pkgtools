# Active Issues

## Existing standalone help overstates repository URL support

The inherited argument documentation for `use_standalone()` advertises
browser and Git URLs. Its local lookup compares an `OWNER/REPO` string
and the remote reader passes the argument straight to the GitHub
repository endpoint. Normalise repository specifications before lookup
or narrow the help to the supported form.

## Adding a managed block to an existing R profile can drop its last line

The existing `.update_fenced_block()` append path uses the last line as
both the start and end of a replacement when neither markers nor an
insertion point exist. A scratch call replaced the last user line. Keep
all input lines when appending a new block.

## R standalone imports compare minimum versions as text

The existing summary uses `max()` on version strings. For example,
`max(c("1.9", "1.10"))` selects `1.9`. Compare parsed versions when
selecting the minimum requirement.

## The README references an absent legacy sticker

`README.md` still embeds `inst/hexsticker/hex-sticker.png`, which is absent
from the current checkout. Remove the obsolete image line when switching
the README to the new package logo.

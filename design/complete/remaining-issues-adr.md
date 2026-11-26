# Empty standalone imports and inherited lifecycle text

Treat an empty YAML sequence as a standalone with no imports. Leave
validation of populated fields in place.

Select the text fallback when inherited Rd contains an HTML conditional.
This retains the lifecycle stage label and keeps the image and its
attributes out of the generated help.

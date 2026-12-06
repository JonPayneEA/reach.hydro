# Verified coefficients

Every fitted coefficient the FEH methods use lives here as one YAML file, and nowhere else. A file
is usable only when it gives all of these, and `feh_sources()` lists which files pass:

```yaml
id: a_short_unique_name
title: What the coefficients are
citation: The source document, author and year
location: The equation or table number and page
verified: true
verified_by: Initials of the person who checked it against the document
verified_on: "2026-12-07"
worked_example: The worked example in the document that the tests reproduce
values:
  name_of_coefficient: 1.234
```

There is no switch to load a file that lacks a field. A method whose coefficients are missing or
unverified raises a not-implemented error. Never add a value from memory.

No coefficient has been added yet. Each arrives with the source document it comes from.

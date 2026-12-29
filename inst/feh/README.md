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

Each coefficient arrives with the source document it comes from. Held so far:

- `qmed_cds_2008`: the rural QMED equation, from Science Report SC050050 (Kjeldsen, Jones and
  Bayliss, 2008), Table 4.5.
- `qmed_donor_2008`: the model error correlation behind the donor weight, from the same report,
  equation 4.15.
- `qmed_donor_short_2008`: the sampling variance of a donor's QMED, for donors with a short
  record, from SC050050 equations 4.6 and 4.8, Table 4.2 and equation 5.3.
- `qmed_cds_2025`: the recalibrated rural QMED equation, from the FEH 2025 statistical method
  update (UKCEH, 2025), Table 3.
- `qmed_donor_multi_2025`: the multiple-donor transfer and its error correlation (section 4).
- `pooling_2025`: SDM5, the 800 station-year group, the 2025 weights and the L-CV urban adjustment (sections 6, 13.1 and 13.3).
- `qmed_gauged_2025`: gauged QMED and its standard error (sections 13.2 and 13.3).
- `urban_adjustment_2025`: the recalibrated urban adjustment factor, from the same report,
  section 5.1 and Table 5.
- `urban_adjustment_1999`: the urban adjustment factor and the growth curve adjustment, from the
  FEH Volume 3 (Reed and Robson, 1999), Chapter 18. The equations were read from the printed page.
- `pooling_2008`: the similarity distance, the weights of the pooled L-moments and the group
  size, from SC050050 equations 8.3 and 8.5 to 8.15, with the GLO curve from FEH Volume 3
  equations 15.6 and 15.8. Equation 8.4 of the report prints the growth curve's exponent without
  its minus sign, and the Volume 3 form is used.
- `fsr_rainfall_runoff_1999`: the FSR rainfall-runoff method, from FEH Volume 4 (Houghton-Carr,
  1999). Its design wetness curve is only a graph, so its points were measured from the page.
- `design_rainfall_fd1913`: areal reduction factors and storm profiles, from the ReFH report
  FD1913/TR (2005), which gives as equations what FEH Volume 4 shows as graphs.

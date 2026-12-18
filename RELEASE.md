# DIETCOST 1.0.0.1

This release improves the reliability and consistency of Monte Carlo diet
simulations and associated nutritional, economic and environmental reports.

## Highlights

- Corrected serving updates, nutrient calculations, food group constraints
  and linked-food validation.
- Improved duplicate diet detection and optional food selection.
- Standardized weekly individual food bounds, with an option to reproduce
  historical scaling.
- Improved handling of missing, zero and one-sided constraints.
- Random restarts after newly saved feasible diets and structurally blocked
  candidates, without relaxing dietary constraints.
- Improved saved-diet reporting and new restart diagnostics.

Four automated regression test scripts cover the simulation and reporting
functions. Feasible diets obtained from two distinct dietary scenarios
were independently verified against their input constraints.

See NEWS.md for the full list of changes.

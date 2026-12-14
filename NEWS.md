
# OmopIndices dev

* Remove the `window` override from index add functions.
* `addPolypharmacy()` and `addBMI` uses now `lookbackDays` instead of `window`.
* Complete internal refactor to include the index definition functionality.
* Add support for Electronic Frailty Index 2 (eFI2).
* Add `hospitalFrailtyCohort`.
* Add `polypharmacyCohort`.
* Add `bmiCohort`
* Eliminate deprecated `addPolypharmacyCount()`.

# OmopIndices 0.3.0

* Join common intersections in simple components by @catalamarti in #71
* Create `charlsonCohort()` function by @catalamarti in #72
* Create `electronicFrailtyIndexCohort()` function by @catalamarti in #73
* create `updatedCharlsonCohort()` by @catalamarti in #74
* Check indexCohort() works by @martaalcalde in #75

# OmopIndices 0.2.0

* Fix concept use of Body Mass Index by @catalamarti in #66
* Add indices specifications to generalise index definition by @catalamarti in #64
* Increase test coverage by @catalamarti in #67
* Add group in polypharmacy by @catalamarti in #68
* Deprecate `addPolypharmacyCount` in favor of `addPolypharmacy`

# OmopIndices 0.1.0

* First package release.

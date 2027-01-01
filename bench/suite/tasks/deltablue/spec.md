# DeltaBlue

For positive N use the acyclic, single-edit subset of DeltaBlue. Required equalities
and projections outrank preferred edits, which outrank stays. A variable's owner is
the constraint determining it. To install an edit, walk its owner path to the
displaced stay, reverse the path and extract the ordered plan. Reuse that plan
until the edit is removed, then restore the stay and original directions.

Build N equalities linking N+1 zero variables with a stay at the last. Edit the
first through 0..99. Build N projections from sources 1..N with stays to destinations
using shared scale 10 and offset 1000. In turn edit the last source to 17, the last
destination to 1050 (inverse projection), scale to 5, and offset to 2000. Each edit
executes its plan ten times. Scale and offset edits each propagate to all N projections.

Sum every required constraint output during plan execution into a signed 64-bit
checksum. Print it, the last chain value, the last source and the last destination,
space-separated with a final newline. No stdin.

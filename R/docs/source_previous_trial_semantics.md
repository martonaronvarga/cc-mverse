# Trial histories

The constructor numbers raw records before sorting or selecting response events. History is resolved before practice, accuracy, correctness, RT and cell-balance exclusions. Use the unfiltered indexed file to audit lag reconstruction.

| Study | Boundary and previous-event rule |
| --- | --- |
| Zeng | Sort by trial index and start a new block at each recorded first trial, even when the condition stays the same. |
| Zhang | Increment the block at pause and practice-pause events. Use the previous response within that block. |
| Yang | Select probes, split at gaps other than five index units and at transitions into or out of practice. Retain the previous probe within the block. |
| Prime–probe and flanker | Retain supplied previous congruency, derive previous correctness in recorded participant order, and flag disagreement with the prior recorded congruency. There are no reliable internal block labels. |

Source-provided labels can describe events absent from the export. A disagreement is a sensitivity flag. Rerun with `--exclude-disagreements` to see how omitting those rows changes eligibility and estimates.

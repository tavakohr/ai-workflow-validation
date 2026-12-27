# Shell changes for Tables 14-5.01 and 14-5.02

The shells come from SAP Templates 13 and 14. They were changed only where the CSR layout differs. This list is for reviewers. It was not sent to the model.

| SAP template | Our shell, as in the CSR |
| --- | --- |
| First row: "Subjects with at least one AE" | "ANY BODY SYSTEM" |
| An "At Least One Event" row under each organ class | The numbers are on the organ class row |
| Example organ classes and terms | Neutral names, such as "PREFERRED TERM 1" |
| Whole number percentages | One decimal |
| Events with no brackets | Events in brackets |
| No rule for a count of 0 | 0, with no percentage and no events. The p-value is blank if both groups have 0 |
| P-value shown as 0.xxx | The same, and >0.99 above 0.99, and an asterisk below 0.15 |
| No sort order | Organ classes in alphabetical order. Terms by High Dose subjects, highest first |
| No tie rule | 14-5.01: alphabetical. 14-5.02: by Low Dose subjects, highest first |
| Note: events which "start or worsen or recur" on or after the start of treatment | Events which "start" on or after the start of treatment |
| Notes on p-values and events, with a [1] mark | The CSR wording of the notes, with no [1] mark |

## Known conflicts left in the packs

- The SAP text counts events that worsen or recur as treatment emergent. The shell note and define.xml count only events that start on or after the first dose. The instructions say the shell comes first.

## Not in the shell

- The CSR cuts long terms to 40 characters, with the indent. The packs ask for full terms. Scoring cuts both the same way.

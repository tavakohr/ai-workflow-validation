# Shell changes for Tables 14-6.01 to 14-6.06

The shells come from SAP Templates 15 to 20. They were changed only where the CSR layout differs. This list is for reviewers. It was not sent to the model.

## All tables

| SAP template | Our shell, as in the CSR |
| --- | --- |
| Example analytes, hematology first | The 30 analytes of the CSR, chemistry first, with their test codes |
| Template titles | The CSR titles. "during" is "During" |

## By table

| Table | SAP template | Our shell, as in the CSR |
| --- | --- | --- |
| 14-6.01 | Visits shown as 2, 4, and so on | Wk 2, Wk 4, and so on |
| 14-6.01 | No rule for a small negative mean | It keeps its minus sign, as -0.0. The CSR shows this 182 times |
| 14-6.02, 14-6.03 | A note that defines one observation per patient | The same text, moved to the shell notes. The CSR does not show it |
| 14-6.02, 14-6.03 | Note [1], Fisher's exact test | The same, moved to the shell notes. The CSR shows the [1] mark but no note |
| 14-6.02, 14-6.03 | No note on percentages | The CSR note on non-missing assessments |
| 14-6.02, 14-6.03 | Analytes in no fixed order | The CSR order. It is not alphabetical and differs from the other tables |
| 14-6.04, 14-6.05 | Low at Baseline columns | Shown only if a subject is low. If not, the CSR note says so |
| 14-6.04, 14-6.05 | Low, Normal, and High rows always shown | A row is shown only if it has a subject. The order is Normal, Low, High |
| 14-6.05, 14-6.06 | No rule for a blank p-value | Blank if all subjects are in one category |
| 14-6.06 | Abnormal at baseline | High at Baseline |
| 14-6.06 | No change and Change rows | Normal and High rows |
| 14-6.06 | Bilirubin 2 x ULN | Total Bili 1.5 x ULN. SAP section 8.3 and define.xml also say 1.5 |
| 14-6.02 to 14-6.06 | A count of 0 has no rule | 0, with no percentage |

The order of Low and High is not certain. No row group in the CSR has both.

## Left out

- One CSR note of Table 14-6.06 describes a result for one subject. It is not in the shell, the reference, or the packs.

## Known conflicts and open points left in the packs

- **Normal range:** SAP section 8.3 calls a value equal to a limit low or high. Section 11.5 says beyond the range. The data also have a range flag, LBNRIND.
- **Fisher's exact test:** SAP section 11.5 says "abnormal (high or low)". That could mean two categories or three. The template has one p-value for the three categories shown. The QC rule uses three.
- **One observation per patient:** the note says low or high if any assessment was abnormal. define.xml flags one record per subject, ANL01FL. The two can differ.
- **Repeated flags:** the End of Treatment records repeat ANL01FL. define.xml does not say this.
- **No baseline value:** the note says that only subjects with baseline results are included.
- **Last value:** the shell says last observed value. define.xml flags the Week 24 visit, also when its result is missing. This matters for bilirubin.
- **define.xml slips:** the formulas for R2A1LO and R2A1HI are swapped, and one rule says LAVAL. The text was not changed.

## Metadata

The packs have the define.xml derivations by parameter, because AVAL, ANRIND, and ANL01FL have different rules for each kind of parameter. Rows with the same text are grouped. The results metadata is not used.

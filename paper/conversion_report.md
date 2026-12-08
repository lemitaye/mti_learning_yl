# Word-to-LaTeX conversion report

The project compiles with pdfLaTeX and BibTeX. The supplied Word and
PDF were treated as authoritative for the manuscript text, including the
title, abstract, keywords, JEL codes, all seven numbered sections, declarations,
five footnotes, and 31 printed references. No prose was rewritten and no
analyses were rerun. The Word file, reference PDF (named
`source/manuscript.pdf` on disk), raw Pandoc output, and Zotero export are unchanged.

## Verification

- Checked the compiled text against a fresh Word extraction and the reference
  PDF, allowing for line wrapping, automatic hyphenation, and pagination.
  Checked both numbered equations and the inline notation against the Word
  equation markup and the original PDF. Corrected the initial Pandoc
  conversion’s mixed upright/italic `MTIintake` and subscript styling.
- All 28 in-text citation groups map to 31 existing Zotero keys. No unmatched
  or ambiguous citations remain. The quotation’s Heugh et al. page locator
  (63), the grouped Benson years, and the original “e.g.,” qualifiers are
  preserved. References print as in Word, with the original display text
  kept separately from the unchanged BibTeX metadata. Zotero’s Google Docs
  editing links were replaced by native citation links.
- Verified the rendered page layout, exhibit numbering and links, table notes,
  figure captions and sources. There are no undefined citations or references
  or overfull boxes in the final LaTeX log. BibTeX reports four nonfatal
  missing fields in the supplied export (Alidou journal, Heugh institution,
  Trudell publisher, Walter and Chuo institution). Nothing was filled in.

## Exhibit recovery

The supplied Word and PDF refer to six tables and three figures but contain
none of the exhibit objects, and there was no `latex/figures/` in the supplied
folder. The exhibits below were copied from the sibling Dropbox/Overleaf
project **MTI and Employment Outcomes - Applied Econ Revision**, using the
order, captions and notes in its `main.tex`. The table and figure files
were copied without changes. The original Word reference list still contains
31 entries. The companion map's full Vujcich attribution is retained in its
source note without adding a new bibliography entry.

| Exhibit | Companion file |
| --- | --- |
| Figure 1 · Employment categories by region | `figures/employ_gr.pdf` |
| Figure 2 · Young Lives survey rounds | `figures/cohort_diagram.tex` and `figures/cohort_diagram_source.png` |
| Figure 3 · Ethiopia study-site map | `figures/map.png` |
| Table 1 · Analysis sample | `tables/table_lean_sample_crosstab.tex` |
| Table 2 · Summary statistics | `tables/tableI_pooled.tex` |
| Table 3 · Employment groups | `tables/tableI_employment_partition.tex` |
| Table 4 · Main employment results | `tables/table_r5_r7_comparison.tex` |
| Table 5 · Test scores | `tables/table_test_score_iv.tex` |
| Table 6 · Addis Ababa estimates | `tables/tableIII.tex` |

Figure 1’s reported shares, Figure 2’s round descriptions, Table 1’s
2,496 total observations (678 in R5 and 1,818 in R7), and Tables 2–3’s
sample counts and employment shares agree with the Word text. The exhibit
versions cannot be checked directly against the Word/PDF exports. No exhibits
were regenerated or substituted from older results.

## Author review

- Confirm the recovered exhibit versions before submission, especially Table 4.
  The source prose says “panels 1 to 4” and “panels 5 to 8,” while the companion
  exhibit has eight columns and two lettered panels. The wording was left intact.
- The Word and PDF title pages have no authors or affiliations. No author block
  was inferred. Add the intended details if this is not an anonymized draft.
- The doubled opening parenthesis in the Section 2 “e.g.” citation cluster and
  the parenthetical “needs to be better articulated” in the introduction are in
  the originals and remain unchanged.

The ZIP contains the editable build files and opens as a new Overleaf project.
Select `main.tex` and **pdfLaTeX**.

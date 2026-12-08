# MTI and Employment — Overleaf project

Upload the ZIP as a new Overleaf project. Select **main.tex** as the main document
and **pdfLaTeX** as the compiler. Overleaf runs BibTeX automatically. Locally,
run `latexmk -pdf main.tex` from this directory.

- `preamble.tex` defines packages, one-inch margins, and line spacing.
- `sections/` contains the title-page material, seven sections, and declarations.
- `appendices/exhibits.tex` assembles the figures and tables after the references.
  Edit exhibits in `figures/` and `tables/`.
- `references.bib` is the supplied Zotero export. Cite new entries with
  `\citet` or `\citep`. The BibTeX style is a small adaptation of `plainnat`.
  It uses the BibTeX records for citation labels and preserves the original
  printed wording of existing entries through `bibliography/source-entries.tex`.
  For a revised entry, update or remove its corresponding transcription there.
  Newly cited keys without a transcription print normally from `references.bib`.

The supplied Word and PDF did not embed the exhibits. The corresponding assets
were recovered from the companion Applied Econ Revision draft. See the separate
conversion report for provenance and review items.

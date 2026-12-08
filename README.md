# MIBS

An R package for **Multiwell Incidence-based Sequencing (MIBS)** datasets.

MIBS is a methodology used by our group to detect clonal expansions within, and
repertoire overlap between, mice by amplifying *Igh* rearrangements by PCR in
multiple 100-cell pools. It was used in
[Nowosad, Mesin, Castro *et al.*, *Nature* 2020](https://doi.org/10.1038/s41586-020-2865-9).

## Interactive app

[**MIBS-App**](https://github.com/tiagobrc/MIBS-App) is a Shiny app built on
this package. With the bundled `sulk1` dataset it lets you:

- filter sequences by read count, number of clone-wells spanned and V gene, and
  collapse in-mouse clones;
- plot the distribution of CDR3 amino-acid Levenshtein distances from a pattern
  of your choice, split by any grouping column (for example tissue), with
  Dunn's multiple-comparison test;
- align a random sample of sequences, search a pattern in the alignment and
  predict clonality from it.

[![MIBS-App: Levenshtein distance distribution split by tissue](https://raw.githubusercontent.com/tiagobrc/MIBS-App/main/img/02-levenshtein-by-tissue.png)](https://github.com/tiagobrc/MIBS-App)

More screenshots are in the [MIBS-App README](https://github.com/tiagobrc/MIBS-App#screenshots).

## Install

```r
# install.packages("remotes")
remotes::install_github("victoraLab/MIBS")
```

## Example

```r
library(MIBS)

# CDR3 amino-acid Levenshtein distance from a pattern, split by tissue
d <- sulk1[sulk1$READ.COUNTS.SUM >= 5, ]
h <- group.dist(d, split.by = d$TISSUE, pattern = "CAREGFAYW")
names(h)
#> [1] "MLN"   "naive" "PP"
head(h$MLN, 3)   # one row per distance: lv, counts, ratio
```

## The `sulk1` dataset

An example MIBS dataset: 29,653 assembled *Igh* sequences described by 49
variables with IMGT/Change-O-style annotations. It covers 20,649 clones from 19
mice (strains GF, MM12 and SPF) and three sample types (MLN, naive and PP).
See `?sulk1` for every variable.

## Functions

- `group.dist()`: Levenshtein distance of the junction amino-acid sequences
  from a pattern, summarised per group as counts and ratios.
- `plot_clone.wells()`, `plot_clone.wells.split()`, `bar_clone.wells()`:
  clone-well size profiles, optionally split by a variable.
- `plot_reads()`: read profile per assembled sequence.
- `sulk_public()`, `sulk_private()`: pipelines for public and private
  clonotypes.
- `wellcol()`, `mf()`: collapse the sequences of each clone within each plate
  and sum their read counts.
- `matchDNAwithAA()`: extract the DNA match for an amino-acid sequence.
- `alignment2Fasta()`: write an alignment to a FASTA file.
- `xdist()`, `lv.up()`, `js`: helpers used by the app (padding a distance
  table, choosing groupable columns, a plotly legend hook).

## The original 2020 notebooks

The repository started as an Rmarkdown notebook for the paper's analysis. When
it became an R package, the notebook files (the `circos/`, `dataset/`,
`results/` and `scripts/` folders, `private.Rmd`, `private.html` and
`public.html`) were removed from the default branch. They are all still in the
history at [`68f2c35`](https://github.com/victoraLab/MIBS/tree/68f2c35), and
`git checkout 68f2c35` restores that layout. `public.Rmd` is kept here for
reference, but it reads files from that layout and will not run on the current
branch without them.

## Citation

Nowosad CR, Mesin L, Castro TBR, *et al.* Tunable dynamics of B cell selection
in gut germinal centres. *Nature* 588, 321-326 (2020).
[doi:10.1038/s41586-020-2865-9](https://doi.org/10.1038/s41586-020-2865-9)

## License

MIT, see [LICENSE.md](LICENSE.md).

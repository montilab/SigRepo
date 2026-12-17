# SigRepo 1.2.0

## New features

- The compare tutorial (`vignette("compare-tutorial")`) walks through
  searching SigRepo for signatures, comparing them with
  `compareSignatures()` by each method, as one list and as query
  against reference, reading the result and drawing it with
  `OmicSignature::signature_similarity_heatmap()`.
- `mapOrthologs()` translates feature ids between mouse and human
  through the new `gene_orthologs` reference table, loaded from
  babelgene (which ships its ortholog tables offline) with
  `updateOrthologFeatureSet()` or the API route `/update_orthologs`. A
  UniProt accession or Ensembl gene id first resolves to its gene symbol
  through the reference table of its own organism, the symbol (or an
  Entrez id directly) joins the ortholog table, and the other species
  comes back as symbol, Ensembl and Entrez id with babelgene’s support
  count and an `ambiguous` flag; unmapped ids stay in the result as `NA`
  rows so coverage is visible. `addOrthologFeatureSet()` is the insert
  half of the loader. Note that proteomics symbols come from UniProt’s
  gene names, which differ from the MGI symbols babelgene uses for some
  genes (mouse p53 is `Tp53` in UniProt and `Trp53` in MGI), so such
  accessions resolve to a symbol but do not cross; on the development
  stack 76 percent of mouse proteomics symbols have an ortholog (#280).
- `compareSignatures()` gains `map_orthologs`, `ortholog_target` and
  `ortholog_ambiguity`. With `map_orthologs = TRUE`, signatures from another organism are
  translated onto the target organism’s id space before the comparison
  (Ensembl gene ids when the target signatures carry them, gene symbols
  otherwise, in which case target signatures with accession ids are
  resolved to symbols as well). A feature with several orthologs keeps
  only the best supported one (the highest `support_n`, ties to the
  alphabetically first symbol); `ortholog_ambiguity = "unique"` keeps
  only one to one orthologs and `"all"` maps a feature onto every
  ortholog, which lets a gene family with many paralogs count several
  times in an overlap (#305). Duplicates within a signature collapse to
  the strongest score, unmapped features are dropped and counted in the verbose
  output, and translated copies are renamed with a `_to_<organism>`
  suffix. A signature that cannot be translated (none of its features
  map, or a bi-directional signature loses every feature of one
  direction) is left out with a warning naming it, and the comparison
  runs on the rest; only when too few signatures remain is it an error.
  The default is unchanged, and the function now says when the organisms
  differ and are being compared as plain strings (#280).
- `mapMetabolites()` converts metabolite names or identifiers between
  HMDB, PubChem, ChEBI, KEGG, METLIN and SMILES through MetaboAnalyst’s
  public compound-mapping service, with no login and no new dependency.
  Give it a character vector and the namespace it is in (`from = "name"`
  by default), and it returns one row per distinct input, in input
  order, with a `matched` flag and the canonical compound name. It is
  the step to run before `addMetabolomicsSignatureSet()` when a
  signature arrives with compound names or KEGG, PubChem or ChEBI ids,
  since SigRepo’s metabolite reference is RefMet-centred with HMDB,
  SMILES and InChIKey cross-references. Long lists go in chunks of 200.
  When tested on 2026-10-15 only name queries returned matches; the
  identifier input types MetaboAnalyst documents are passed through as
  documented but came back unmatched (#281, serves \#171).

- `updateSignatureMetadata()` corrects the descriptive fields of a
  stored signature without replacing it (#292). Name any of `phenotype`,
  `description`, `keywords`, `covariates`, `cutoff_description`, `PMID`,
  `year`, `sample_type` and `platform`, and only those change: the
  features, the difexp table, the name, organism, direction type, assay
  type, owner and visibility are never touched, and the hash key stays
  the same. Only the owner or an admin may call it, as with
  `updateSignature()`. A new phenotype is added to the database, an
  unknown sample type or platform is an error, and the change is one
  transaction, so a failure changes nothing. A phenotype that differs
  from a stored one only by letter case renames the stored one when no
  other signature uses it, and is an error otherwise. It returns,
  invisibly, one row holding each named field before and after. For a `bi-directional`
  signature it warns when the new phenotype does not read `<A> vs <B>`
  for the two group labels.

## Improvements

- `getSignature()` is faster: about twice as fast for signatures with
  difexp tables and three times for those without (#261). Requested ids are
  filtered in the database, access checks and feature lookups run once per
  call instead of once per signature, and difexp tables are fetched as
  column JSON (`format = "columns"` on the `get_difexp` route), a third of
  the old size. The full speedup needs a server with SigRepo_Server#175; an
  older server ignores the format and the client reads its usual reply, so
  the results are the same either way.

## Breaking changes

- `mergeDifexp()` returns a list of `matrices` and `metadata` instead of a
  bare matrix (#282, #300). `value_col` takes several columns, and
  `matrices` holds one features x signatures matrix per column, named by it
  (`res$matrices$score`, `res$matrices$p_value`), all with the same rows and
  columns; a single column gives a list of one. A duplicated feature's row
  is chosen once, by the first column (largest absolute score by default),
  and every matrix takes its value from that row, so a cell's score and
  p-value belong to the same probe; `collapse = "mean"` averages each column
  instead. A signature lacking one of the columns keeps an all-`NA` column in
  that matrix, with a warning. `metadata` is a data frame with one row per
  signature, in column order, holding `signature_name`, the database
  `signature_id` (`NA` for objects supplied directly), every scalar field of
  the signatures' metadata (`organism`, `phenotype`, `platform`, `PMID`,
  cutoffs, ...; vector fields such as `keywords` collapsed with `"; "`,
  nested lists such as `others` left out) and one count per matrix,
  `n_<value_col>`, the number of non-`NA` cells in that signature's column.
  Together they play the role of a SummarizedExperiment's assays and
  `colData` while staying plain base R objects. Code that used the result as
  a matrix needs `$matrices$score` (or the name of its `value_col`).
- `addSignature()`, `updateSignature()` and `addCollection()` now enforce
  the phenotype rule (#291). For a `bi-directional` signature,
  `phenotype` must be exactly `<treatment> vs <control>`: the two
  `group_label` values joined by `vs` with single spaces, treatment
  first. Positive scores mean higher in the treatment, so every feature
  with a positive score must carry the treatment label and every feature
  with a negative score the control label. For a continuous trait the
  high end plays the treatment (`Older vs Younger`), and where neither
  group is a control the group with the positive scores goes first. A
  bi-directional signature therefore needs exactly two `group_label`
  values; features with an `NA` or zero score are ignored, and without
  numeric scores either order of the two labels is accepted.
  `uni-directional` and `categorical` signatures are exempt. Uploads
  with free text (`Aging`), another separator (`vs.`, `versus`, `_vs_`)
  or the two labels in the wrong order now stop with an error that shows
  the phenotype to use. Signatures already stored are not changed. The
  bundled examples follow the rule: `omic_signature_1` to
  `omic_signature_4` and `Myc_reduce_mice_liver_24m` use
  `MYC Reduce vs WT`, and `LLFS_Aging_Gene_2023` uses `Older vs Younger`;
  the group labels of the last two were renamed from `Group1` and
  `Group2` to match. See the Phenotype rule section of `?addSignature`.


# SigRepo 1.1.0

## Breaking changes

`runHypeR()` and `prepareHypeRSignatures()` now follow hypeR’s own
interface.

- `runHypeR()` requires `organism` and `test`, with no default for
  either:
  `runHypeR(omic_signature = sig, organism = "Homo sapiens", test = "hypergeometric", genesets = ...)`.
  `organism` replaces `msigdb_species` (it is the MSigDB species with
  `genesets = "msigdb"`), and a SigRepo signature whose
  `metadata$organism` is different (ignoring case), or missing, is an
  error, so human and mouse signatures run in separate calls. Before,
  the species silently defaulted to `"Homo sapiens"` and mixed organisms
  were not detected.

- hypeR, msigdbr, fgsea, ggplot2, openxlsx and hypeR.GEM are now
  imported rather than suggested, so they install with SigRepo.

- `runHypeR()` returns hypeR’s `hyp` or `multihyp` instead of
  `list(result, signatures, metadata)`, and hypeR’s functions
  (`hyp_dots()`, `hyp_emap()`, `hyp_to_rmd()`, …) work on it directly.
  The type follows the input, as in hypeR: a `hyp` for a single
  signature (one `OmicSignature`, id or name) with hypergeometric
  `split = FALSE`, otherwise a `multihyp`, even when only one query is
  left. `hyp_show()` takes a single `hyp`,
  e.g. `hyp_show(res$data[[1]])`.

- Each `hyp$info` ends with SigRepo provenance in a fixed order:
  `SigRepo Signature ID`, `SigRepo Signature Name`, `Group Label`,
  `Symbol Source`, `SigRepo Direction`, `SigRepo Ranked Table`,
  `SigRepo Score Column`, `SigRepo Split`, `SigRepo Background Source`,
  `SigRepo Features Unmapped`, `SigRepo Query Genes Removed`,
  `SigRepo Genesets Dropped`, `SigRepo Genesets Dropped List`,
  `SigRepo FDR Scope`.

- `method` is now `test = c("hypergeometric", "kstest")`. The
  `"hypergeo"`, `"ks"` and `"gsea"` aliases are gone; use
  `test = "kstest"` for a ranked test. `power` changes only the kstest
  `score`: `1`, the default, weights hits by |score|; `0` runs hypeR’s
  ranked (unweighted) signature, so its `score` and
  `Signature Type = "ranked"` match hypeR’s documentation. The p-value
  and FDR come from hypeR’s unweighted, one-sided KS test and do not
  depend on `power`; it finds genesets enriched toward the top of the
  ranking, which is why every kstest also runs a `| down` query on the
  negated scores.

- kstest and fgsea always test both ends of the ranking; there is no
  `direction` argument. kstest returns `"<label> | up"` (the scores) and
  `"<label> | down"` (the negated scores) for every ranking, with the
  FDR adjusted across both (`fdr_scope = "run"`); fgsea returns its ES
  &gt; 0 and ES &lt; 0 pathways as `"<label> | up"` and
  `"<label> | down"`. Both rank the whole difexp as one list, not split
  by `group_label` (categorical signatures are ranked per category). A
  single signature therefore gives a `multihyp` for both tests, and
  hypeR-native `signature` input for kstest is tested as given and
  reversed.

- `absolute` is removed from `runHypeR()`. hypeR marks it as not
  implemented, and every run now uses `absolute = FALSE`.

- `fdr = 1` (was 0.05) and `pval = 1` (new) match `hypeR::hypeR()`.

- Hypergeometric runs follow the BS831 `hyperEnrichment()` conventions
  (montilab.github.io/BS831), which differ from plain hypeR:

  - `background = NULL` (the default) uses each signature’s measured
    genes from its difexp, “the number of annotated genes in the
    dataset”. It uses 23467 instead when there is no difexp (silently)
    or when the difexp looks filtered (with a warning): a
    transcriptomics difexp under 10,000 rows, a difexp no more than
    twice its signature, or every `p_value`/`pvalue`/`adj_p` at most
    0.05. kstest keeps 23467, since the ranked list is its universe.
    Pass `background = 23467` for hypeR’s behaviour or `"difexp"` to
    force the difexp.
  - `min_query_genes = 4` skips, with a warning, a query with fewer than
    4 genes found in the genesets (`min.drawsize`).
  - `fdr_scope = "run"` adjusts p-values across every query and geneset
    in the call (`mht = TRUE`); `fdr_scope = "query"` adjusts within
    each query, as hypeR does. `pval`/`fdr` filter on the chosen FDR.
    With a gene-vector or `"difexp"` background, a hypergeometric query
    is first reduced to the background genes (hypeR reduces only the
    genesets), with a warning, so a gene-vector background can give
    different p-values than a plain `hypeR::hypeR()` call on the
    unreduced query.

- `genesets` is required: `genesets = "msigdb"` with `msigdb_collection`
  (and optional `msigdb_species`, `msigdb_subcollection`), or your own
  named list / `hypeR::gsets` / `hypeR::rgsets`. `msigdb_*` without
  `"msigdb"` is an error.

- `split_by_group` is now `split` and defaults to `TRUE` (one
  hypergeometric vector per `group_label`). Categorical signatures with
  scores are split by category and score sign
  (`"<label> | <group> | up"`/`"| down"`), and kstest ranks each
  category’s own difexp rows; a single categorical signature therefore
  returns a `multihyp` for kstest.

- kstest skips a ranking whose scores are all equal (`constant_score`)
  or all one sign (`unsigned_score`), per category for categorical
  signatures: such a ranking cannot say which class a geneset is
  enriched in. `split_by_direction`, `feature_col` and `...` are
  removed.

- `prepareHypeRSignatures()` returns `list(signatures, info, skipped)`.

- Signatures that cannot produce a query are skipped with a warning
  instead of aborting the run.

## New

- `mergeDifexp()` merges the difexp tables of several signatures into
  one numeric matrix, one row per feature and one column per signature,
  the shape that signature-by-signature correlation, clustering, PCA and
  reference databases for tools such as `signatureSearch` expect.
  Signatures are given by id, by name or as `OmicSignature` objects, as
  in `compareSignatures()`. `value_col` picks the difexp column that
  fills the matrix (`"score"` by default; `"logfc"`, `"p_value"`,
  `"adj_p"` or any other column work), `features` keeps the union or the
  intersection of features, and `collapse` reduces a feature’s several
  probe rows to one value: `"max_abs"` (default), `"min"` for p-value
  columns, `"mean"` or `"first"`.

- `searchExternal()` asks the public signature search engines what looks
  like a SigRepo signature. Give it a signature by id, name or
  `OmicSignature`, and it translates the features to gene symbols
  (reference table first, then biomaRt for Ensembl IDs), picks the
  organism, and queries Rummagene (gene sets mined from PMC
  supplementary tables), RummaGEO (up/down gene sets computed from GEO
  RNA-seq) and CORESH (GEO datasets ranked by how strongly the genes are
  coregulated), one, two or all three in one call. Every result is a
  data frame with the same first twelve columns, so the sources compare
  side by side; `direction = "both"` sends the up and down features
  separately. CORESH results carry the shareable results page as
  `attr(x, "job_url")`. Human and mouse only for RummaGEO and CORESH, at
  most 500 genes (#265, serves \#82).

- `writeSignatureSearchScript()` writes an R script that runs a LINCS
  connectivity search for one signature with Bioconductor’s
  `signatureSearch`: which perturbations produce the signature’s
  expression pattern, and which reverse it. SigRepo does not run the
  search or depend on `signatureSearch`, whose reference database is
  about 2.5 GB; the script is run wherever `signatureSearch` is
  installed, and saves the result table as a CSV and a plot of the
  strongest hits as a PDF. The query is the signature’s features by the
  sign of `score`, strongest first. Only human transcriptomics
  signatures with at least 10 features in each direction can be searched
  (#252).

- `runHypeR()`, `prepareHypeRSignatures()` and `getHypeRGenesets()`
  document which arguments are required (the signatures and genesets,
  plus `organism` and `test` for `runHypeR()`) and which are optional
  with a default, including what `NULL` means for `background`,
  `query_names` and `seed`. `getHypeRDifexp()`, `hypeRToExcel()`,
  `hypeRDotData()`, `hypeREnrichmentData()`, `hypeRSignatureKey()`,
  `plotHypeRDots()`, `plotHypeREnrichment()` and `plotHypeRMap()` have
  the same section; most need only the result object, and the enrichment
  functions also need `geneset` (and `query` for a result with several
  queries). The error for a call with no signatures now names
  `signature` alongside `signature_id`, `signature_name` and
  `omic_signature`.

- The annotation tutorial (`vignette("annotation-tutorial")`) walks
  through searching SigRepo for signatures, running `runHypeR()` and
  plotting the results.

- Plotting for `runHypeR()` results, drawn from the result objects:
  `plotHypeRDots()` (one column per query with the same top genesets for
  every query, a readable -log10 significance scale, one-query results
  supported, and `color_by = "score"` for NES/score),
  `plotHypeREnrichment()` (running enrichment score with the leading
  edge for kstest and fgsea, Venn diagram for hypergeometric, for any
  geneset without `plotting = TRUE`) and `plotHypeRMap()` (hypeR’s
  enrichment/hierarchy maps, returning `NULL` with a warning where hypeR
  would error). Every plot is titled with the test that was run
  (“Hypergeometric test”, “KS test”, “GSEA (fgsea)”) unless `title` is
  given. Dot plots of several signatures group each signature’s columns
  under a short code (`S1`, `S2`, …) labelled by group or direction,
  with the full names in the caption (`hypeRSignatureKey()` returns that
  key); a single signature is named in the subtitle.
  `signature_key = FALSE` draws full query names at 45 degrees instead,
  without clipping. For fgsea, `plotHypeREnrichment()` and
  `hypeREnrichmentData()` take the signature name as `query` and name
  the whole ranking rather than its up/down side (`summary$ranking`).
  `hypeRDotData()` and `hypeREnrichmentData()` return the underlying
  data. A kstest `| down` query ranks the negated scores, so its `score`
  is negated back onto the original ranking and `color_by = "score"`
  shows genesets enriched at the bottom as negative, as fgsea’s NES
  does. `ggplot2` is in Suggests.

- `runHypeR(test = "fgsea")` runs GSEA with `fgsea::fgseaMultilevel()`,
  ported from hypeR’s fgsea vignette wrapper. Unlike hypeR’s kstest,
  whose p-values ignore the score weights and test only the top of the
  ranking, fgsea gives weighted permutation p-values, NES and the
  leading edge for both tails in one run. Pathways are split by the sign
  of their enrichment score into `"<query> | up"` and `"<query> | down"`
  hyps. `seed = 1` makes the p-values reproducible without touching the
  session’s random-number state; `fgsea_args` passes fgsea options such
  as `minSize`/`maxSize`. The results work with `hyp_dots()`,
  `hyp_emap()`, `rctbl_build()`, `hyp_to_rmd()` and `hypeRToExcel()`.

- `getHypeRGenesets()` returns a named, versioned `hypeR::gsets` for
  MSigDB. Mouse requests for human collections (e.g. C2, C5) now use
  ortholog mapping.

- `hypeRToExcel()` writes a `hyp`/`multihyp` with Excel-safe, unique
  sheet names (hypeR’s `hyp_to_excel()` fails on names over 31
  characters, which most SigRepo signature names are) and an `index`
  sheet mapping each sheet to its query and signature.

- kstest `ks_source = c("difexp", "signature")`: `"signature"` ranks the
  signature table, for signatures stored without a difexp.

- `query_names`: a function of the query info table that returns the
  query names,
  e.g. `function(info) paste(info$signature_id, info$group_label, sep = "_")`.

- `prepareHypeRSignatures()$info` gains a `direction` column.

- `signature =` takes hypeR-native input (a character vector, a named
  numeric vector, or a named list of those) instead of SigRepo
  signatures, and still gets backgrounds, the kstest guards, provenance
  and the return-type rule.

- `getHypeRDifexp()` returns each signature’s difexp with
  `resolved_symbol`, so you can apply your own cutoffs and pass the
  genes to `signature =`.

- `background` can be a named list giving each signature its own
  background (number, gene vector or `"difexp"`), keyed by signature
  label or ID.

- `hypeR (>= 2.0.0)` in Imports.

## Fixes

- A kstest query with a single geneset (passed that way, or left after
  the zero-weight and full-coverage drops) now runs instead of failing
  with hypeR’s “dim(X) must have a positive length”; its FDR equals its
  p-value.

- A gene-vector or `"difexp"` background now reduces kstest and fgsea
  rankings to the background genes as well as the genesets, as it
  already did for hypergeometric gene lists, with the same warning and
  `SigRepo Query Genes Removed` count. A ranking left with no genes is
  skipped.

- Gene symbols resolve from the table’s symbol column, then
  (hypergeometric) difexp symbols joined on `probe_id`, then the
  reference table by `feature_name` and organism. `probe_id` is no
  longer read as an identifier, and one signature’s symbol column no
  longer leaks into the next.

- The `probe_id` join to difexp symbols matches on (`probe_id`,
  `feature_name`), so a `probe_id` repeated in difexp no longer hands a
  row another feature’s symbol. Without `feature_name` it joins on
  `probe_id` only when that is unique.

- Query names are always unique (`"X | Up"`, `"X | Up (2)"`).

- The kstest ranked list keeps the positive score when a gene’s scores
  tie on `|score|` with opposite signs, so it no longer depends on
  difexp row order.

- `runHypeR()` errors on an invalid `background` (e.g. `"Difexp"`); both
  functions error on a `split` that is not `TRUE`/`FALSE` and on
  `omic_signature` supplied together with
  `signature_id`/`signature_name`.

- kstest drops, with a warning, genesets hypeR cannot score: those whose
  hits all have score 0 (`power != 0`) and those containing every query
  gene (any power). hypeR would otherwise error or put scores on the
  wrong genesets. Dropped genesets are also left out of the FDR
  adjustment, and are listed in each `hyp$info`.

- With `plotting = FALSE`, the empty placeholder plots hypeR stores for
  every geneset are removed. They were most of the object’s size (about
  46 MB for a Hallmark `hyp`).

- A signature’s gene symbols are resolved once per call, so a kstest
  with `background = "difexp"` no longer looks up the reference table
  twice.

- With `background = "difexp"`, a hypergeometric query is reduced to the
  genes its difexp measured, with a warning; hypeR reduces only the
  genesets.

- A query left with no genesets or no genes is skipped with a warning
  instead of aborting the whole run.

## Process

- R CMD check and the validation workflow run on `dev` and on pull
  requests into it, not only on `master`, so a change is checked before
  it reaches the staging instance (#235).
- CONTRIBUTING describes the dev model: `dev` is what gets worked on and
  what staging runs, `master` is what sigrepo.org runs and gains commits
  only through a release pull request, and a hotfix on `master` is
  merged back into `dev` the same day. It also says that `Closes #NNN`
  on a pull request into `dev` fires only when the release pull request
  carries the change into `master` (#237, \#239).
- The `connect-sigrepo-mcp` skill no longer lists the withdrawn
  `run_enrichment` MCP tool and now names `rummagene_enrich`, so its
  count of nine tools is right (#251).

# SigRepo 1.0.0

- Documentation: <https://montilab.github.io/SigRepo/>
- GitHub: <https://github.com/montilab/SigRepo/>
- Uni-directional signatures may omit scores: the four
  `add*SignatureSet()` functions no longer require a non-empty `score`,
  which is stored as NULL and comes back as NA. `addSignature()` now
  rolls back and errors if the feature step stored no rows, instead of
  returning a signature id for an empty signature. Needs OmicSignature
  &gt;= 1.4.1, which keeps NA-score rows (#258,
  montilab/SigRepo\_Server#89).
- `searchSignature()` searches instead of matching exactly: a term
  matches a field exactly when an exact match exists anywhere in that
  column, otherwise as a substring, so `signature_name = "M005"` finds
  every name containing it while `sample_type = "liver"` still returns
  only liver. Numbers match exactly, blank terms are ignored, and terms
  are literal (no regular expressions; LIKE wildcards are escaped).
  `type`, `assay_type`, `keywords`, `PMID`, `year`, `has_difexp`,
  `description` and `covariates` are new filters, and `type` and
  `assay_type` are validated against their declared members (#233,
  \#230, \#231).
- `R/hypeR_examples.R`, a Shiny UI module left over from prototyping the
  server’s Annotate tab, is removed from the package source along with
  its `.Rbuildignore` line. It was never built, exported or referenced
  (#248).
- `addUser()` and `updateUser()` now grant privileges on the database
  the connection is on instead of a hard-coded `sigrepo` schema, and
  `checkDBTable()` reads `SHOW TABLES` by position, so seeding and
  lookups work on a database with any name (#245,
  montilab/SigRepo\_Server#130).
- Breaking: the signature-type and platform fields follow the server’s
  renamed schema. The `direction_types` data object is now
  `signature_types` and `checkDirectionType()` is now
  `checkSignatureType()`; the `platform_name` argument of
  `searchSignature()`, `searchPlatform()` and `deletePlatform()`, and
  the `platform_name` input column of `addPlatform()`, are now
  `platform`, with no deprecated alias. Metadata is read and written as
  `type` and `platform`, so `getSignature()` and
  `createOmicCollection()` no longer silently drop a signature’s
  platform. Needs OmicSignature &gt;= 1.4.0 (#242).
- `updateSignature()` is limited to the signature’s owner or an admin,
  checked before anything changes, so a shared editor can no longer
  leave a signature with no features or access rows. A failed update now
  restores the users and collections the signature was shared with
  (#214, \#215).
- `compareSignatures()` ranks by the `pvalue` column when a ranking
  signature has no `p_value`, and by `adj_p` with a warning when it has
  neither, for `ks_rank`, `ks_score` and `gsea` (#212).
- Client fixes: feature-name searches in `searchProteomicsFeatureSet()`
  and `searchGeneticVariantsFeatureSet()` return `organism_id`;
  `updateSignature()` and `addSignatureWithID()` upload the difexp
  again; `checkTableInput()` replaces every missing value and fills a
  missing uni-directional `group_label` with “All Features”;
  `createOmicSignature()` takes the difexp’s `feature_name` spelling
  when it differs from the reference only in case; connections are
  closed on error paths too (#202-#209).
- Lookups use the database indexes while matching exactly as before,
  which makes `getSignature()` and other reads much faster (#200).

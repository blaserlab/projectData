# projectData

[![CRAN version](https://www.r-pkg.org/badges/version/projectData)](https://CRAN.R-project.org/package=projectData)

projectData attaches installed data packages ("collections") in a session
without reading their data, exposes objects through deferred bindings that are
read on first use (with a message beforehand), resolves name conflicts through
explicit choices (a primary collection, per-object preferences, optional suffix
aliases), records provenance, and provides a loader interface for resources that
need format-specific restoration.

## Installation

Install projectData from [CRAN](https://CRAN.R-project.org/package=projectData):

```r
install.packages("projectData")
```

## Quick start

```r
library(projectData)
data_attach(c("rnaseqData", "proteinData"))  # inventory + attach; no data read
counts_rna                                   # message, then opened on first use
data_catalog()                               # metadata only
data_get(c("counts_rna", "meta_rna"))        # explicit access, several at once
```

If two attached packages define the same name, resolve it with
`data_prefer()`, `data_primary()` or a `suffix`, or use
`data_get(name, collection = )`. `data_query()` shows what packages contain and
which names would collide, without attaching or remembering anything.
`data_detach()` removes collections and forgets them.

See `vignette("projectData")` and `vignette("adapters")`. Installation of data
packages (including from tarballs) is separate from attaching them.

## Where it fits

`data()`, lazy loading and `pkg::object` already work well for a single data
package, and projectData complements them. It addresses coordination problems
that arise when a project uses several independently distributed collections:
overlapping object names, large or disk-backed resources that should stay
unopened until used, formats that need their own restoration step, and the need
to see which installed package version and library each object came from.
Ordinary data packages work without changes; optional manifests and adapters
cover special formats. It does not install or update data packages and does not
replace CRAN, Bioconductor or Zenodo. If `data()` already meets your needs, you
can keep using it.

## Adapter ecosystem

Adapters are optional extensions that let projectData distribute and retrieve
datasets that need specialized persistence or reconstruction. **Ordinary R
objects stored in conventional `.rda` files do not need an adapter.** Data
frames, matrices, lists and other self-contained objects work as described
above. An adapter is only for specialized disk-backed datasets, whose objects
depend on external matrix files or a format-specific reconstruction procedure.
With an adapter they use the same discovery and loading workflow, and the core
package gains no format-specific dependencies.

| Adapter | Purpose |
|---|---|
| [`projectData.monocle3`](https://github.com/blaserlab/projectData.monocle3) | Portable distribution of disk-backed Monocle3 `cell_data_set` objects using BPCells |
| [`projectData.Seurat`](https://github.com/blaserlab/projectData.Seurat) | Portable distribution of Seurat objects with BPCells-backed assay layers, including supported lazy transformations |

Both use projectData's discovery, registration, deferred loading and provenance
framework, and each implements its own format-specific loading strategy; their
storage behavior differs, so see each README for details.

Install projectData from CRAN and an adapter separately. Installing projectData
does not install Seurat, Monocle3 or BPCells, and installing an adapter does not
install its full runtime stack either (see the adapter READMEs for that,
including HDF5 and Bioconductor requirements).

```r
install.packages("projectData")

# Adapter only, from the blaserlab R-universe
install.packages(
  "projectData.monocle3",  # or "projectData.Seurat"
  repos = c("https://blaserlab.r-universe.dev", "https://cloud.r-project.org")
)
```

Adapter datasets are used through the same interface as any other dataset. The
package and dataset names below are illustrative:

```r
projectData::data_catalog()

cds <- projectData::data_get("my_cds", package = "myMonocleDataPackage")
seurat_obj <- projectData::data_get("my_seurat", package = "mySeuratDataPackage")
```

projectData defines the loader interface and manages registration and deferred
access; adapter packages implement the format-specific reconstruction. A data
package names its adapter in its manifest, so users never attach the adapter
themselves. See `vignette("adapters")` for the loader contract.

## Scope and limits

* Not a package manager, not an out-of-memory computation engine, and no
  guarantee of reproducibility: class compatibility, software versions,
  backing files and platform readers still matter.
* Detaching never deletes backing files, so objects you hold can keep reading
  them. Replacing or removing the installed package is a different event:
  disk-backed objects that reference installed files may stop working.
* `conflicted` and `library(include.only = )` handle export conflicts and
  selection; projectData adds collection inventory, deferred access beyond lazy
  data, format restoration and provenance.
* ExperimentHub/remote retrieval is a possible future extension, not
  implemented.
* IDE completion or previews may force deferred bindings; see
  `inst/ide-repro/`.
* Authoring manifests against a package source tree needs a file system that
  can create symbolic links; installed packages and prepared directories do not.
* Monocle3, Seurat and BPCells support is provided by the separate
  `projectData.monocle3` and `projectData.Seurat` adapter packages; the core has
  no dependency on any of them. The vignette `adapters` builds a small
  disk-backed adapter step by step.

## License

MIT, copyright holder Brad Blaser. `DESCRIPTION` declares `MIT + file LICENSE`;
`LICENSE` holds the year and copyright holder, and `LICENSE.md` the full text.

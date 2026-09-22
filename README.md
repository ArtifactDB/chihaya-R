# HDF5 utilities for alabaster

|Environment|Status|
|---|---|
|[BioC-release](https://bioconductor.org/packages/release/bioc/html/chihaya.html)|[![Release OK](https://bioconductor.org/shields/build/release/bioc/chihaya.svg)](http://bioconductor.org/checkResults/release/bioc-LATEST/chihaya/)|
|[BioC-devel](https://bioconductor.org/packages/devel/bioc/html/chihaya.html)|[![Devel OK](https://bioconductor.org/shields/build/devel/bioc/chihaya.svg)](http://bioconductor.org/checkResults/devel/bioc-LATEST/chihaya/)|

This package used to implement file representations for delayed operations,
as defined in the [specification of the same name](https://github.com/ArtifactDB/chihaya).
However, this functionality has since been absorbed into the [**alabaster.matrix**](https://github.com/ArtifactDB/alabaster.matrix) package.
We've repurposed this package to define low-level utitilies for interacting with HDF5 files,
to provide some more control than what is offered by **rhdf5**.

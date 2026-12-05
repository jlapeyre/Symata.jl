"""
    symata_version()

Return the version of Symata, as recorded in its `Project.toml`.
"""
symata_version() = pkgversion(@__MODULE__)

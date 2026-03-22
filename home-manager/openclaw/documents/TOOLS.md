# TOOLS.md

Available tool notes (Nix-managed — edit in the repo, not the workspace):

- **exec**: shell commands run under the allowlist policy; only safeBins are permitted.
- **fs**: file operations are restricted to the workspace directory.
- Plugins add their own tools automatically; see `bundledPlugins` in the Nix config.

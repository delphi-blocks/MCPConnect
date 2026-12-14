# Dependencies

1. [Neon Library](https://github.com/paolo-rossi/delphi-neon)
2. [Logify Library](https://github.com/delphi-blocks/Logify)
3. [JOSE Library](https://github.com/paolo-rossi/delphi-jose-jwt) — in `JOSE`, required
   by `MCPConnect.Security.Token.JOSE`. Remove the `DELPHI_JOSE_JWT` define from
   `Source/MCPConnect.inc` to build without it.

MCPConnect needs a recent Neon: `MCPConnect.Configuration.MCP` uses the
`INeonSchemaConfiguration` API (Neon commit `434aa16`, "Move JSON Schema settings
to a dedicated INeonSchemaConfiguration", or later). The token validator uses
`TJSONWebKey` from JOSE (JWK support, added in August 2026). If you have older
copies, update them with `git pull` in each folder, then rebuild and install the
Neon and JOSE packages before building the MCPConnect packages: the packages
link the installed `Neon.dcp` and `JOSE.dcp`, not the sources in `Libs`.
   
# Install

In the Libs folder:

```bash
git clone https://github.com/paolo-rossi/delphi-neon Neon
git clone https://github.com/delphi-blocks/Logify Logify
git clone https://github.com/paolo-rossi/delphi-jose-jwt JWT
```

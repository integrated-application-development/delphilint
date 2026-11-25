# DelphiLint CLI – design note

Status: prototype (branch `feature/delphilint-cli`).

## Goal

Run a DelphiLint/SonarDelphi analysis from the command line, e.g. in a CI pull request
check, without starting the TCP server and without a client speaking its protocol. The CLI
must give the same issues as the server for the same input, and reuse the server's analysis
code instead of copying it.

## How the server runs an analysis today

1. `App` creates `%APPDATA%\DelphiLint\plugins` (fails if `%APPDATA%\DelphiLint` is missing),
   starts `TlvConnection` and hands every message to `AnalysisServer`.
2. **INITIALIZE** (`AnalysisServer.initialize`): builds a `SonarHost` (standalone stub, or
   `SonarQubeHost` over `HttpSonarApi` in connected mode). `CachingPluginDownloader` fetches
   the Delphi plugins from SonarQube into the plugin cache; if the host has none (always in
   standalone mode), `FallbackPluginProvider` takes `DEFAULT-sonar-delphi-<version>.jar` from
   the cache or downloads it from GitHub (`SonarDelphiDownloader`). It then creates an
   `AnalysisOrchestrator` from an `EngineStartupConfiguration` (BDS path, compiler version,
   plugin paths). The orchestrator loads the plugins and starts SonarLint's
   `GlobalAnalysisContainer` – this is most of the fixed start-up cost.
3. **ANALYZE** (`AnalysisServer.analyze`): picks the host for the request – connected
   (`SonarQubeHost`), standalone with default rules (`DefaultStandaloneSonarHost`, when
   `disabledRules` is null) or standalone with all rules except the disabled ones
   (`ConfigurableStandaloneSonarHost`). It reads the project properties file
   (`SonarProjectProperties`), calls `AnalysisOrchestrator.runAnalysis` (active rules from the
   host, input files, charset detection, `SonarServerUtils.postProcessIssues` for resolved
   issues and metadata in connected mode) and converts the `DelphiIssue`s into the response.

Everything below the `server` package's protocol classes is independent of TCP.

## What the CLI reuses

Unchanged, from the new module `delphilint-core`:

| Purpose | Classes |
| --- | --- |
| Engine start and analysis | `AnalysisOrchestrator`, `EngineStartupConfiguration`, `DelphiIssue`, `TextRange`, charset detection, input files |
| Rule sets | `DefaultStandaloneSonarHost`, `ConfigurableStandaloneSonarHost` |
| Connected mode | `SonarQubeHost`, `HttpSonarApi`, `SonarServerUtils` (post-processing) |
| Plugins | `CachingPluginDownloader`, `DownloadedPlugin`, `FallbackPluginProvider`, `SonarDelphiDownloader`, `Version` |
| Project properties | `SonarProjectProperties` |

The CLI adds only argument parsing (`CliOptions`), the rules file reader (`DisabledRules`),
the in-process run (`CliAnalysis`, the equivalent of one INITIALIZE plus one ANALYZE) and the
JSON report (`IssueReport`).

## What was factored out of the server

The server module mixed the protocol with the analysis code. The analysis code moved, without
any code change, into a new Maven module `server/delphilint-core`:

- packages `analysis`, `remote` (incl. `sonarqube`, `standalone`)
- `maintenance.FallbackPlugin*`, `maintenance.SonarDelphiDownloader`
- `server.plugin.*` and `server.SonarProjectProperties`
- their unit tests and test resources (and the `.gitattributes` entry for the charset test files)

Package names were kept so that the move is a pure `git mv` and the diff stays reviewable.
`delphilint-server` now depends on `delphilint-core`; the CLI depends on `delphilint-core`
only, not on the server.

Follow-up for upstream (not done, to keep the diff small): move `server.plugin` and
`server.SonarProjectProperties` to a neutral package (e.g. `plugin`, `analysis`), since they
no longer live in the server module.

## What stays in the server

`App`, `TlvConnection`, `AnalysisServer`, `LintMessage`, `MessageCategory`, the request and
response messages, `SonarDelphiLogOutput`, `LogCleaner` and the server's `log4j2.xml`
(file logging below the working directory). The protocol and the Delphi client are untouched.

## CLI

```
java -jar delphilint-cli-<version>.jar --base-dir DIR --bds-path DIR --compiler-version VER
    (--plugin-jar JAR | --sonar-delphi-version VER | --sonar-host-url URL --project-key KEY)
    [--properties FILE] [-D KEY=VALUE ...] [--disabled-rules FILE]
    [--output FILE] [--fail-on-issues] [--verbose] FILE...
```

- Input files: positional arguments and/or `--input-list FILE`; all must lie below
  `--base-dir`. Pass `.pas`/`.dpr` files – a `.dproj` as input gives no issues.
- Search path, defines and unit scope names come as analysis properties
  (`sonar.delphi.searchPath`, `sonar.delphi.conditionalDefines`, `sonar.delphi.unitScopeNames`,
  **comma-separated**), from `--properties` and/or `-D`.
- Standalone: `--plugin-jar` uses a jar as is (no cache, no download – good for CI with a
  checksum-verified jar); `--sonar-delphi-version` uses the server's plugin cache and download.
  `--disabled-rules` has the server's semantics: a non-empty list activates *all* rules except
  the listed ones; no list (or an empty file) runs the SonarDelphi default rules.
- Connected: `--sonar-host-url`, `--project-key`; the token is read from the environment
  variable `SONAR_TOKEN` (`--token-env` names another one). It is never logged or written.
- Output: JSON to stdout or `--output`. The issue objects have the field names of the
  server's ANALYZE result (`ruleKey`, `message`, `file` as absolute path, `range`,
  `metadata`), sorted by file and position. Logging goes to stderr; without `--verbose` only
  errors and one summary line.
- Exit codes: `0` success, `1` issues found and `--fail-on-issues`, `2` any error (bad
  arguments, missing files, SonarQube errors, engine or classpath errors).
- Nothing is written outside the output file, the plugin cache (only with
  `--sonar-delphi-version` or connected mode) and `java.io.tmpdir`.

## Build fix found on the way

A local build of unmodified `master` (Maven 3.9.11, maven-assembly-plugin 3.8.0) produces a
`delphilint-server` jar that fails at start-up: the predefined `jar-with-dependencies`
descriptor keeps the first copy of a duplicated class, and the dependency order puts

- `sonarlint-core` 9.8 (a shaded jar with its own copies of the SonarLint 9.3.1 classes) before
  `sonarlint-plugin-commons`/`-plugin-api` 9.3.1 → `NoSuchMethodError` on
  `PluginsLoader$Configuration`, `NoClassDefFoundError: org/slf4j/LoggerFactory`, and
- `sonarlint-core`'s `Language` before the one of `sonarlint-core-overrides` →
  `NoSuchFieldError: Language.DELPHI`.

The released 1.3.0 jar does not have the problem. The CLI uses its own assembly descriptor
(`delphilint-cli/src/assembly/jar-with-dependencies.xml`) with a fixed order: overrides,
SonarLint 9.3.1 artifacts, everything else, `sonarlint-core` last. All 7393 `org.sonar*`,
Spring and `slf4j-sonar-log` entries of the resulting jar match the released 1.3.0 server jar
byte for byte (CRC), except the recompiled `Language` override. The same descriptor would fix
the server jar; that is a separate upstream change.

## Known environment gotchas

- Connected mode on Windows: the NIO selector opens a Unix domain socket in the temp folder;
  long paths or folders below `%APPDATA%` make it fail ("Unable to establish loopback
  connection"). Pass `-Djdk.net.unixdomain.tmpdir=<short folder>` to `java`.
- `java.io.tmpdir` is the engine's work directory; point it to a job-specific folder in CI.

## Verification (prototype)

On two units of a production Delphi code base, standalone, SonarDelphi 1.21.0, a rules
file with 60 disabled rules and the same properties for both runs: the CLI reports the same
6 issues (file, range, rule, message) as the DelphiLint 1.3.0 server driven over TCP
(CLI 48–70 s, server 65 s; run times vary with machine load, the analysis itself
dominates). Connected mode against a SonarQube server (project quality profile, plugins
downloaded from the server): 9 identical issues (CLI 48 s, server 57 s).

A plugin jar that fails to load makes the engine log an error and analyze with zero rules; the
CLI detects the missing SonarDelphi plugin and exits with code 2 instead of reporting "no
issues".

Not verified yet: the `--sonar-delphi-version` download path.

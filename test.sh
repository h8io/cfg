#!/bin/bash

set -euxo pipefail

# cleanFull also empties sbt's machine-wide disk cache. A compilation restored from it skips the compiler, and with it
# the scoverage plugin, so the instrumentation data that coverage measurements are written next to would be missing.
sbt --server scalafmtSbtCheck +scalafmtCheckAll \
    cleanFull pages/clean +coverage +testFull \
    +coverageSummary +coverageAggregate +coverageSummaryCheck \
    +doc +packagedArtifacts +pages/unidoc pages/mdoc psiNpm/npmPackage
# the npm package @h8io/psi as a program uses it, from target/npm: run by node, its declarations checked by tsc
node --test impl/psi-npm/src/test/node/psi.test.mjs
impl/psi-npm/node_modules/.bin/tsc -p impl/psi-npm/src/test/ts
(cd pages && npm ci && npm run build)

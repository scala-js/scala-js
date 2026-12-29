#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtnoretry ++$scala ir$v/test linkerInterface$v/test \
    linker$v/compile testAdapter$v/test \
    ir$v/mimaReportBinaryIssues \
    linkerInterface$v/mimaReportBinaryIssues linker$v/mimaReportBinaryIssues \
    testAdapter$v/mimaReportBinaryIssues &&
sbtnoretry ++$scala ir$v/compile:doc \
    linkerInterface$v/compile:doc linker$v/compile:doc \
    testAdapter$v/compile:doc
  

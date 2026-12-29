#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtnoretry \
    $sbtPluginProject/Compile/doc \
    $sbtPluginProject/mimaReportBinaryIssues \
    scalastyleCheck \
    linkerProfile/compile &&
sbtnoretry $sbtPluginProject/scripted
  

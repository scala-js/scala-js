#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtnoretry ++$scala linker$v/test &&
sbtnoretry linkerPrivateLibrary/test &&
sbtnoretry ++$scala irJS$v/test &&
sbtnoretry ++$scala linkerInterfaceJS$v/test &&
sbtnoretry ++$scala linkerJS$v/test &&
sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSStage in testSuite.v$v := FastOptStage" \
    ++$scala irJS$v/test &&
sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSStage in testSuite.v$v := FastOptStage" \
    ++$scala linkerInterfaceJS$v/test &&
sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSStage in testSuite.v$v := FastOptStage" \
    ++$scala linkerJS$v/test &&
sbtnoretry ++$scala testSuite$v/bootstrap:test &&
sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSStage in testSuite.v$v := FastOptStage" \
    ++$scala testSuite$v/bootstrap:test &&
sbtnoretry ++$scala irJS$v/mimaReportBinaryIssues \
    linkerInterfaceJS$v/mimaReportBinaryIssues linkerJS$v/mimaReportBinaryIssues
  

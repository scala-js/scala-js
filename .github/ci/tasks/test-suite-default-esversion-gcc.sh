#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    jUnitTestOutputsJS$v/test testBridge$v/test &&
sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test $testSuite$v/testHtmlJSDom &&
sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    $testSuite$v/test &&
sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))" \
    $testSuite$v/test &&
sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
    'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    $testSuite$v/test
  

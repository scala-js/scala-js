#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    jUnitTestOutputsJVM$v/test jUnitTestOutputsJS$v/test testBridge$v/test \
    'set scalaJSStage in Global := FullOptStage' jUnitTestOutputsJS$v/test testBridge$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    $testSuite$v/test $testSuite$v/testHtmlJSDom &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test \
    $testSuite$v/testHtmlJSDom &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)).withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List(\"org.scalajs.testsuite\"))))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    $testSuite$v/test &&
# The following tests the same thing whether testMinify is true or false; we also set it for regularity.
sbtretry ++$scala "set Global/enableMinifyEverywhere := $testMinify" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test
  

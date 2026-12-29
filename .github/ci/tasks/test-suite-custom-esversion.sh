#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion).withAllowBigIntsForLongs(true)))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion).withAllowBigIntsForLongs(true)).withOptimizer(false))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    ++$scala $testSuite$v/test &&
sbtretry \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    ++$scala $testSuite$v/test &&
sbtretry \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test
  

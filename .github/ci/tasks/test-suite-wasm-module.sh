#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry ++$scala \
    "set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    wasmInteropTests$v/Test/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)).withMinify(true).withSemantics(_.optimized))" \
    wasmInteropTests$v/Test/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in wasmInteropTests.v$v ~= makeCompliant" \
    wasmInteropTests$v/Test/run &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test
  

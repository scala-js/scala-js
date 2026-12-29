#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    helloworld$v/run &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withPrettyPrint(true))" \
    helloworld$v/run &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in reversi.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    reversi$v/fastLinkJS \
    reversi$v/fullLinkJS &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in jUnitTestOutputsJS.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in testBridge.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    jUnitTestOutputsJS$v/test testBridge$v/test \
    'set scalaJSStage in Global := FullOptStage' \
    jUnitTestOutputsJS$v/test testBridge$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    'set scalaJSStage in Global := FullOptStage' \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    $testSuite$v/test &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    testingExample$v/testHtml &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    'set scalaJSStage in Global := FullOptStage' \
    testingExample$v/testHtml &&
sbtretry ++$scala \
    'set Global/enableWasmEverywhere := true' \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))" \
    irJS$v/fastLinkJS
  

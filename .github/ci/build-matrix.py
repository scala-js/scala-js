#!/usr/bin/env python3
"""CI matrix and task scripts, ported 1:1 from the Jenkinsfile.

Usage:
  build-matrix.py matrix <auto|quick|full> <event_name>
      Prints the GitHub Actions matrix (JSON list of entries) for the
      selected matrix.
  build-matrix.py script '<taskDef JSON>'
      Prints the shell script (prelude + task) for one matrix entry.
"""

import json
import sys

CI_SCRIPT_PRELUDE = r'''
# Java, sbt and Node.js are provided by the GitHub Actions setup steps.
# Java is selected per matrix entry by the workflow, so this is a no-op.
setJavaVersion() {
  echo "Using Java $1 (provided by the workflow)"
  java -version
}

SBT_ARGS="-J-Xmx5G -J-Xss4m"

# Define sbtretry and sbtnoretry

sbtretry() {
  local TIMEOUT=45m
  echo "RUNNING timeout -k 5 $TIMEOUT sbt" "$@"
  timeout -k 5 $TIMEOUT sbt $SBT_ARGS "$@"
  local CODE=$?
  if [ "$CODE" -eq 124 ]; then
    echo "TIMEOUT after" $TIMEOUT
  fi
  if [ "$CODE" -ne 0 ]; then
    echo "RETRYING timeout -k 5 $TIMEOUT sbt" "$@"
    timeout -k 5 $TIMEOUT sbt $SBT_ARGS "$@"
    CODE=$?
    if [ "$CODE" -eq 124 ]; then
      echo "TIMEOUT after" $TIMEOUT
    fi
    if [ "$CODE" -ne 0 ]; then
      echo "FAILED TWICE"
      echo "Command was: sbt" "$@"
      return $CODE
    fi
  fi
}

sbtnoretry() {
  echo "RUNNING sbt" "$@"
  sbt $SBT_ARGS "$@"
  CODE=$?
  if [ "$CODE" -ne 0 ]; then
    echo "FAILED"
    echo "Command was: sbt" "$@"
    return $CODE
  fi
}
'''

TASKS = {
  "main": r'''
    setJavaVersion $java
    npm install &&
    sbtretry ++$scala helloworld$v/run &&
    sbtretry 'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withPrettyPrint(true))' \
        ++$scala helloworld$v/run &&
    sbtretry 'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withOptimizer(false))' \
        ++$scala helloworld$v/run &&
    sbtretry 'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withSemantics(_.withAsInstanceOfs(CheckedBehavior.Unchecked)))' \
        ++$scala helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("helloworld"))))' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        'set scalaJSStage in Global := FullOptStage' \
        helloworld$v/run &&
    sbtretry ++$scala testingExample$v/testHtmlJSDom &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in testingExample.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in testingExample.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        testingExample$v/testHtml &&
    sbtretry 'set scalaJSStage in Global := FullOptStage' \
        ++$scala testingExample$v/testHtmlJSDom  &&
    sbtretry ++$scala testSuiteJVM$v/test testSuiteExJVM$v/test &&
    sbtretry ++$scala testSuite$v/test &&
    sbtretry ++$scala \
        testSuite$v/saveForStabilityTest \
        testSuite$v/checkStability \
        testSuite$v/forceRelinkForStabilityTest \
        testSuite$v/checkStability \
        testSuite$v/clean \
        testSuite$v/checkStability &&
    sbtretry ++$scala testSuiteEx$v/test &&
    sbtretry 'set scalaJSStage in Global := FullOptStage' \
        ++$scala testSuiteEx$v/test &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in testSuiteEx.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in testSuiteEx.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        testSuiteEx$v/test &&
    sbtretry ++$scala testSuite$v/test:doc library$v/test compiler$v/test &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        reversi$v/fastLinkJS \
        reversi$v/fullLinkJS &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("reversi"))))' \
        'set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        reversi$v/fastLinkJS \
        reversi$v/fullLinkJS &&
    sbtretry ++$scala \
        reversi$v/fastLinkJS \
        reversi$v/fullLinkJS \
        reversi$v/checksizes &&
    sbtretry ++$scala \
        'set Global/enableMinifyEverywhere := true' \
        reversi$v/checksizes &&
    sbtretry ++$scala javalibintf/compile:doc compiler$v/compile:doc library$v/compile:doc \
        testInterface$v/compile:doc testBridge$v/compile:doc &&
    sbtretry ++$scala headerCheck &&
    sbtretry ++$scala partest$v/fetchScalaSource &&
    sbtretry ++$scala \
        javalibintf/mimaReportBinaryIssues \
        library$v/mimaReportBinaryIssues \
        testInterface$v/mimaReportBinaryIssues \
        jUnitRuntime$v/mimaReportBinaryIssues
  ''',

  "test-suite-default-esversion": r'''
    setJavaVersion $java
    npm install &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        jUnitTestOutputsJVM$v/test jUnitTestOutputsJS$v/test testBridge$v/test \
        'set scalaJSStage in Global := FullOptStage' jUnitTestOutputsJS$v/test testBridge$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        $testSuite$v/test $testSuite$v/testHtmlJSDom &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test \
        $testSuite$v/testHtmlJSDom &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)).withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List("org.scalajs.testsuite"))))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        $testSuite$v/test &&
    # The following tests the same thing whether testMinify is true or false; we also set it for regularity.
    sbtretry ++$scala 'set Global/enableMinifyEverywhere := $testMinify' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test
  ''',

  "test-suite-default-esversion-gcc": r'''
    setJavaVersion $java
    npm install &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        jUnitTestOutputsJS$v/test testBridge$v/test &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test $testSuite$v/testHtmlJSDom &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withAvoidLetsAndConsts(false).withAvoidClasses(false)))' \
        $testSuite$v/test &&
    sbtretry ++$scala 'set Global/enableGCCEverywhere := true' \
        'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        $testSuite$v/test
  ''',

  "test-suite-custom-esversion-force-polyfills": r'''
    setJavaVersion $java
    npm install &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := ("$esVersion" != "ES5_1"))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        ++$scala $testSuite$v/test
  ''',

  "test-suite-custom-esversion": r'''
    setJavaVersion $java
    npm install &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion).withAllowBigIntsForLongs(true)))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion).withAllowBigIntsForLongs(true)).withOptimizer(false))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        ++$scala $testSuite$v/test &&
    sbtretry \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        ++$scala $testSuite$v/test &&
    sbtretry \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        ++$scala $testSuite$v/test &&
    sbtretry 'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.ESModule))' \
        'set scalaJSStage in Global := FullOptStage' \
        ++$scala $testSuite$v/test
  ''',

  "test-suite-webassembly": r'''
    setJavaVersion $java
    npm install &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSLinkerConfig in helloworld.v$v ~= (_.withPrettyPrint(true))' \
        helloworld$v/run &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in reversi.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        reversi$v/fastLinkJS \
        reversi$v/fullLinkJS &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in jUnitTestOutputsJS.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in testBridge.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        jUnitTestOutputsJS$v/test testBridge$v/test \
        'set scalaJSStage in Global := FullOptStage' \
        jUnitTestOutputsJS$v/test testBridge$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        testingExample$v/testHtml &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSStage in Global := FullOptStage' \
        testingExample$v/testHtml &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)).withWasmFeatures(_.withUseJSPI($jspi).withExperimentalUseCustomDescriptors($customDescriptors)))' \
        irJS$v/fastLinkJS
  ''',

  "test-suite-wasm-module": r'''
    setJavaVersion $java
    npm install &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        wasmInteropTests$v/Test/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)).withMinify(true).withSemantics(_.optimized))' \
        wasmInteropTests$v/Test/run &&
    sbtretry ++$scala \
        'set scalaJSLinkerConfig in wasmInteropTests.v$v ~= (_.withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in wasmInteropTests.v$v ~= makeCompliant' \
        wasmInteropTests$v/Test/run &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        $testSuite$v/test &&
    sbtretry ++$scala \
        'set Global/enableWasmEverywhere := true' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withModuleKind(ModuleKind.WasmModule).withWasmFeatures(_.withExperimentalUseCustomDescriptors($customDescriptors)))' \
        'set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))' \
        'set scalaJSStage in Global := FullOptStage' \
        $testSuite$v/test
  ''',

  # For the bootstrap tests to be able to call
  # `testSuite/test:fastOptJS`, `scalaJSStage in testSuite` must be
  # `FastOptStage`, even when `scalaJSStage in Global` is `FullOptStage`.

  "bootstrap": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry ++$scala linker$v/test &&
    sbtnoretry linkerPrivateLibrary/test &&
    sbtnoretry ++$scala irJS$v/test &&
    sbtnoretry ++$scala linkerInterfaceJS$v/test &&
    sbtnoretry ++$scala linkerJS$v/test &&
    sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSStage in testSuite.v$v := FastOptStage' \
        ++$scala irJS$v/test &&
    sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSStage in testSuite.v$v := FastOptStage' \
        ++$scala linkerInterfaceJS$v/test &&
    sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSStage in testSuite.v$v := FastOptStage' \
        ++$scala linkerJS$v/test &&
    sbtnoretry ++$scala testSuite$v/bootstrap:test &&
    sbtnoretry 'set scalaJSStage in Global := FullOptStage' \
        'set scalaJSStage in testSuite.v$v := FastOptStage' \
        ++$scala testSuite$v/bootstrap:test &&
    sbtnoretry ++$scala irJS$v/mimaReportBinaryIssues \
        linkerInterfaceJS$v/mimaReportBinaryIssues linkerJS$v/mimaReportBinaryIssues
  ''',

  "tools": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry ++$scala ir$v/test linkerInterface$v/test \
        linker$v/compile testAdapter$v/test \
        ir$v/mimaReportBinaryIssues \
        linkerInterface$v/mimaReportBinaryIssues linker$v/mimaReportBinaryIssues \
        testAdapter$v/mimaReportBinaryIssues &&
    sbtnoretry ++$scala ir$v/compile:doc \
        linkerInterface$v/compile:doc linker$v/compile:doc \
        testAdapter$v/compile:doc
  ''',

  # These are agnostic to the Scala version
  "sbt-plugin-and-scalastyle-linker-profile": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry \
        $sbtPluginProject/Compile/doc \
        $sbtPluginProject/mimaReportBinaryIssues \
        scalastyleCheck \
        linkerProfile/compile &&
    sbtnoretry $sbtPluginProject/scripted
  ''',

  "partest-noopt": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry ++$scala partestSuite$v/test:compile &&
    sbtnoretry ++$scala "partestSuite$v/testOnly -- $partestopts --showDiff"
  ''',

  "partest-fastopt": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry ++$scala partestSuite$v/test:compile &&
    sbtnoretry ++$scala "partestSuite$v/testOnly -- $partestopts --fastOpt --showDiff"
  ''',

  "partest-fullopt": r'''
    setJavaVersion $java
    npm install &&
    sbtnoretry ++$scala partestSuite$v/test:compile &&
    sbtnoretry ++$scala "partestSuite$v/testOnly -- $partestopts --fullOpt --showDiff"
  '''
}

main_java_version = "17"
other_java_versions = ["21"]
all_java_versions = other_java_versions + [main_java_version]

main_scala_version = "2.12.21"
main_scala_versions = ["2.12.21", "2.13.18"]
other_scala_versions = [
  "2.12.15",
  "2.12.16",
  "2.12.17",
  "2.12.18",
  "2.12.19",
  "2.12.20",
  "2.13.6",
  "2.13.7",
  "2.13.8",
  "2.13.9",
  "2.13.10",
  "2.13.11",
  "2.13.12",
  "2.13.13",
  "2.13.14",
  "2.13.15",
  "2.13.16",
  "2.13.17",
]
scala3_version = "3.9.0"

all_es_versions = [
  "ES5_1",
  "ES2015",
  # "ES2016", # Technically we have the '**' operator dependent on ES2016, but it's not enough to justify testing this version
  "ES2017",
  "ES2018",
  # "ES2019", # We do not use anything specifically from ES2019
  "ES2020",
  # "ES2021", # We do not use anything specifically from ES2021
  "ES2022", # the 'd' flag for RegExp, and minimum version for Wasm
  "ES2026", # We do not use anything specifically from ES2023-ES2026, but always test the latest to avoid #4675
]
default_es_version = "ES2015"
min_wasm_es_version = "ES2022"
latest_es_version = "ES2026"

false_and_true_strings = ["false", "true"]

# The 'quick' matrix
quick_matrix = []
for scala_version in main_scala_versions:
  for java_version in all_java_versions:
    quick_matrix.append(dict(task="main", scala=scala_version, java=java_version))
    quick_matrix.append(dict(task="tools", scala=scala_version, java=java_version))
  quick_matrix.append(dict(task="test-suite-default-esversion", scala=scala_version, java=main_java_version, testMinify="false", testSuite="testSuite"))
  quick_matrix.append(dict(task="test-suite-default-esversion", scala=scala_version, java=main_java_version, testMinify="true", testSuite="testSuite"))
  quick_matrix.append(dict(task="test-suite-default-esversion-gcc", scala=scala_version, java=main_java_version, testSuite="testSuite"))
  quick_matrix.append(dict(task="test-suite-custom-esversion", scala=scala_version, java=main_java_version, esVersion="ES5_1", testSuite="testSuite"))
  for custom_descriptors in false_and_true_strings:
    for jspi in false_and_true_strings:
      quick_matrix.append(dict(task="test-suite-webassembly", scala=scala_version, java=main_java_version, esVersion=min_wasm_es_version, jspi=jspi, customDescriptors=custom_descriptors, testMinify="false", testSuite="testSuite"))
    quick_matrix.append(dict(task="test-suite-wasm-module", scala=scala_version, java=main_java_version, customDescriptors=custom_descriptors, testSuite="testSuite"))
    quick_matrix.append(dict(task="test-suite-wasm-module", scala=scala_version, java=main_java_version, customDescriptors=custom_descriptors, testSuite="testSuiteEx"))
  quick_matrix.append(dict(task="test-suite-webassembly", scala=scala_version, java=main_java_version, esVersion=latest_es_version, jspi="false", customDescriptors="false", testMinify="false", testSuite="testSuite"))
  quick_matrix.append(dict(task="test-suite-webassembly", scala=scala_version, java=main_java_version, esVersion=min_wasm_es_version, jspi="false", customDescriptors="false", testMinify="false", testSuite="testSuiteEx"))
  quick_matrix.append(dict(task="test-suite-default-esversion", scala=scala_version, java=main_java_version, testMinify="false", testSuite="scalaTestSuite"))
  quick_matrix.append(dict(task="test-suite-custom-esversion", scala=scala_version, java=main_java_version, esVersion="ES5_1", testSuite="scalaTestSuite"))
  quick_matrix.append(dict(task="test-suite-webassembly", scala=scala_version, java=main_java_version, esVersion=min_wasm_es_version, jspi="false", customDescriptors="false", testMinify="false", testSuite="scalaTestSuite"))
  quick_matrix.append(dict(task="bootstrap", scala=scala_version, java=main_java_version))
  quick_matrix.append(dict(task="partest-fastopt", scala=scala_version, java=main_java_version, partestopts=""))
  quick_matrix.append(dict(task="partest-fastopt", scala=scala_version, java=main_java_version, partestopts="--wasm"))
for es_version in all_es_versions:
  quick_matrix.append(dict(task="test-suite-custom-esversion-force-polyfills", scala=main_scala_version, java=main_java_version, esVersion=es_version, testSuite="testSuite"))
for java_version in all_java_versions:
  # the `scala` version is irrelevant here
  # We exclude JDK 21 because our sbt scripted tests use old sbt versions (on purpose), which do not support JDK 21
  if java_version != "21":
    quick_matrix.append(dict(task="sbt-plugin-and-scalastyle-linker-profile", scala=main_scala_version, java=java_version, sbtPluginProject="sbtPlugin2_12"))
  quick_matrix.append(dict(task="sbt-plugin-and-scalastyle-linker-profile", scala=main_scala_version, java=java_version, sbtPluginProject="sbtPlugin3"))
quick_matrix.append(dict(task="tools", scala=scala3_version, java=main_java_version))

# The 'full' matrix
full_matrix = list(quick_matrix)
for scala_version in other_scala_versions:
  full_matrix.append(dict(task="main", scala=scala_version, java=main_java_version))
for scala_version in main_scala_versions:
  for java_version in other_java_versions:
    # NOTE: Faithfully ported from the Jenkinsfile, where these are added to
    # the quick matrix *after* the full matrix was cloned from it. Hence they
    # end up in the quick matrix only (and the second one is a duplicate).
    quick_matrix.append(dict(task="test-suite-default-esversion", scala=scala_version, java=java_version, testMinify="false", testSuite="testSuite"))
    quick_matrix.append(dict(task="test-suite-webassembly", scala=scala_version, java=main_java_version, esVersion=min_wasm_es_version, jspi="false", customDescriptors="false", testMinify="false", testSuite="testSuite"))
  full_matrix.append(dict(task="partest-noopt", scala=scala_version, java=main_java_version, partestopts=""))
  full_matrix.append(dict(task="partest-noopt", scala=scala_version, java=main_java_version, partestopts="--wasm"))
  full_matrix.append(dict(task="partest-fullopt", scala=scala_version, java=main_java_version, partestopts=""))
  full_matrix.append(dict(task="partest-fullopt", scala=scala_version, java=main_java_version, partestopts="--wasm"))

MATRICES = {
  "quick": quick_matrix,
  "full": full_matrix,
}


def full_task_name(task_def):
  name = task_def["task"]
  for key, value in task_def.items():
    if key != "task":
      name += f" {key}={value}"
  return name


def render_script(task_def):
  task_name = task_def["task"]
  if task_name not in TASKS:
    sys.exit(f"Nonexistent task '{task_name}'")
  task_str = TASKS[task_name]

  for key, value in task_def.items():
    if key != "task":
      task_str = task_str.replace("$" + key, value)

  suffix = "_".join(task_def["scala"].split(".")[0:2])
  if suffix.startswith("3_"):
    suffix = "3"
  task_str = task_str.replace("$v", suffix)

  return CI_SCRIPT_PRELUDE + task_str


def select_matrix(selected_matrix, event_name):
  # Auto-select a matrix if it was not explicitly specified
  if selected_matrix == "auto":
    if event_name == "pull_request":
      reason = "is a PR"
      selected_matrix = "quick"
    else:
      started_by_timer = event_name == "schedule"
      reason = f"is not a PR, startedByTimer = {started_by_timer}"
      selected_matrix = "full" if started_by_timer else "quick"
    print(f"Auto-selected matrix: {selected_matrix} ({reason})", file=sys.stderr)
  else:
    print(f"Explicit matrix: {selected_matrix}", file=sys.stderr)

  if selected_matrix not in MATRICES:
    sys.exit(f"Nonexistent matrix '{selected_matrix}'")
  return MATRICES[selected_matrix]


def main():
  mode = sys.argv[1]
  if mode == "matrix":
    matrix = select_matrix(sys.argv[2], sys.argv[3])
    # Jenkins keyed its parallel branches by full task name, so duplicates
    # collapse into a single job. Do the same here.
    entries = {}
    for task_def in matrix:
      if task_def["task"] not in TASKS:
        sys.exit(f"Nonexistent task '{task_def['task']}'")
      name = full_task_name(task_def)
      entries[name] = dict(name=name, java=task_def["java"], taskdef=json.dumps(task_def))
    print(json.dumps(list(entries.values())))
  elif mode == "script":
    print(render_script(json.loads(sys.argv[2])))
  else:
    sys.exit(f"Unknown mode '{mode}'")


if __name__ == "__main__":
  main()

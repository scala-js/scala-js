#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry ++$scala helloworld$v/run &&
sbtretry 'set scalaJSStage in Global := FullOptStage' \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withPrettyPrint(true))" \
    ++$scala helloworld$v/run &&
sbtretry "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withOptimizer(false))" \
    ++$scala helloworld$v/run &&
sbtretry "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withSemantics(_.withAsInstanceOfs(CheckedBehavior.Unchecked)))" \
    ++$scala helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withESFeatures(_.withAllowBigIntsForLongs(true)))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.CommonJSModule))" \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List(\"helloworld\"))))" \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    helloworld$v/run &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in helloworld.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    'set scalaJSStage in Global := FullOptStage' \
    helloworld$v/run &&
sbtretry ++$scala testingExample$v/testHtmlJSDom &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in testingExample.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in testingExample.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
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
    "set scalaJSLinkerConfig in testSuiteEx.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in testSuiteEx.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    testSuiteEx$v/test &&
sbtretry ++$scala testSuite$v/test:doc library$v/test compiler$v/test &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallestModules))" \
    "set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
    reversi$v/fastLinkJS \
    reversi$v/fullLinkJS &&
sbtretry ++$scala \
    "set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleSplitStyle(ModuleSplitStyle.SmallModulesFor(List(\"reversi\"))))" \
    "set scalaJSLinkerConfig in reversi.v$v ~= (_.withModuleKind(ModuleKind.ESModule))" \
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
  

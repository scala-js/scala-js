#!/bin/sh
# Variables are injected via the environment by .github/workflows/ci.yml.

. .github/ci/sbt-functions.sh

sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    'set scalaJSStage in Global := FullOptStage' \
    ++$scala $testSuite$v/test &&
sbtretry "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withESFeatures(_.withESVersion(ESVersion.$esVersion)))" \
    "set Seq(jsEnv in $testSuite.v$v := new NodeJSEnvForcePolyfills(ESVersion.$esVersion), MyScalaJSPlugin.wantSourceMaps in $testSuite.v$v := (\"$esVersion\" != \"ES5_1\"))" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= makeCompliant" \
    "set scalaJSLinkerConfig in $testSuite.v$v ~= (_.withOptimizer(false))" \
    ++$scala $testSuite$v/test
  

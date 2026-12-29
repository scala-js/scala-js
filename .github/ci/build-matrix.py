#!/usr/bin/env python3
"""CI matrix, ported 1:1 from the Jenkinsfile.

Usage:
  build-matrix.py <auto|quick|full> <event_name>
      Prints the GitHub Actions matrix (JSON list of entries) for the
      selected matrix. Each entry runs tasks/<task>.sh with the entry's
      fields as environment variables.
"""

import json
import os
import sys

TASKS_DIR = os.path.join(os.path.dirname(os.path.abspath(__file__)), "tasks")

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


def binary_version_suffix(scala_version):
  suffix = "_".join(scala_version.split(".")[0:2])
  if suffix.startswith("3_"):
    suffix = "3"
  return suffix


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
  matrix = select_matrix(sys.argv[1], sys.argv[2])
  # Jenkins keyed its parallel branches by full task name, so duplicates
  # collapse into a single job. Do the same here.
  entries = {}
  for task_def in matrix:
    if not os.path.isfile(os.path.join(TASKS_DIR, task_def["task"] + ".sh")):
      sys.exit(f"Nonexistent task '{task_def['task']}'")
    name = full_task_name(task_def)
    entries[name] = dict(task_def, name=name, v=binary_version_suffix(task_def["scala"]))
  print(json.dumps(list(entries.values())))


if __name__ == "__main__":
  main()

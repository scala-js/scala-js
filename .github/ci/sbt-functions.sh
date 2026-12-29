# Shared helpers for the CI task scripts in tasks/.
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

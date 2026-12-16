set -eu
set -f # disable globbing
export IFS=' '

set -x

echo "Uploading paths to attic" $OUT_PATHS
echo "Uploading derivations to attic" $DRV_PATH
export HOME=/Users/cfeeley
exec /run/current-system/sw/bin/attic push workstation:cfeeley "$OUT_PATHS" "$DRV_PATH"

#!/usr/bin/env bash
# Saves an ownership snapshot every half hour for a few hours, pushing each to the
# ownership-data branch and starting a publish of the site after it.
#
# collect-ownership.yml runs this, in a checkout of main with the ownership-data branch beside it
# in .ownership-data. A single GitHub job doing the waiting is steadier than leaving the timing to
# GitHub's scheduler, which started a scheduled run only every few hours.
#
# Settings, by environment variable:
#   LOOP_MINUTES   how long to keep going (default 330: a job may run for 6 hours)
#   INTERVAL       seconds between snapshots, each on a multiple of it past the hour (default 1800)
#   MIN_GAP        minutes: a game saved more recently than this is left alone (default 25), so a
#                  run that starts soon after the last one ended doesn't save twice
#   DATA           the ownership-data checkout (default .ownership-data)
#
# Writes to $GITHUB_OUTPUT:
#   ended=true     the pre-season is over: there is nothing to continue with
#   failed=true    a game or a push failed at some point (the run should end as failed)

set -u
data="${DATA:-.ownership-data}"
interval="${INTERVAL:-1800}"
output="${GITHUB_OUTPUT:-/dev/null}"
end=$(( $(date +%s) + ${LOOP_MINUTES:-330} * 60 ))
failed=false

while true; do
  uv run collect/ownership.py snapshot "$data" --min-gap "${MIN_GAP:-25}"
  code=$?
  if [ "$code" -eq 3 ]; then
    echo "The pre-season is over; nothing more to collect."
    echo "ended=true" >> "$output"
    break
  elif [ "$code" -ne 0 ]; then
    failed=true
  fi

  if [ -n "$(git -C "$data" status --porcelain)" ]; then
    git -C "$data" add -A
    git -C "$data" -c user.name="github-actions[bot]" -c user.email="41898282+github-actions[bot]@users.noreply.github.com" \
      commit --quiet -m "Ownership snapshot $(date -u +'%Y-%m-%d %H:%M') UTC"
    # A failed push is tried again once; what is not pushed stays in the checkout and goes up
    # with the next snapshot.
    if git -C "$data" push --quiet origin ownership-data || { sleep 10; git -C "$data" push --quiet origin ownership-data; }; then
      gh workflow run publish.yml --ref main || echo "::warning::Could not start a publish of the site."
    else
      echo "::error::Could not push the snapshot to the ownership-data branch."
      failed=true
    fi
  fi

  now=$(date +%s)
  next=$(( now - now % interval + interval ))
  if [ "$next" -ge "$end" ]; then
    break
  fi
  echo "Next snapshot at $(date -u -d "@$next" +'%H:%M' 2>/dev/null || echo "$next") UTC."
  sleep $(( next - now ))
done

echo "failed=$failed" >> "$output"

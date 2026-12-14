#!/usr/bin/env bash
set -euo pipefail

branch=update-quickjs-ng
watched=(libregexp.c libregexp.h libregexp-opcode.h)

cd "$(git rev-parse --show-toplevel)"

if [ "$(gh pr list --head "$branch" --state open --json number --jq length)" != 0 ]; then
  echo "A $branch PR is already open; merge or close it first"
  exit 0
fi

old=$(git rev-parse HEAD:quickjs)
git -C quickjs fetch --quiet --depth=1 origin HEAD
new=$(git -C quickjs rev-parse FETCH_HEAD)

if git -C quickjs diff --quiet "$old" "$new" -- "${watched[@]}"; then
  echo "libregexp unchanged between ${old:0:7} and ${new:0:7}"
  exit 0
fi

changed=$(git -C quickjs diff --stat "$old" "$new" -- "${watched[@]}")
git -C quickjs checkout --quiet "$new"

title="Update QuickJS-NG to ${new:0:7}"
body="Upstream changed libregexp between \`${old:0:7}\` and \`${new:0:7}\`.

https://github.com/quickjs-ng/quickjs/compare/$old...$new

\`\`\`
$changed
\`\`\`"

git switch --quiet -C "$branch"
git add quickjs
git -c user.name="github-actions[bot]" \
    -c user.email="41898282+github-actions[bot]@users.noreply.github.com" \
    commit --quiet -m "$title" -m "$body"
git push --quiet --force origin "$branch"
gh pr create --head "$branch" --title "$title" --body "$body"

#!/bin/bash
# The posted QA videos of a PR, as pictures a reviewer can read.
#
#   qa-evidence.sh fetch <pr> <dir>
#       downloads every video the PR's recordings comments hold into <dir> and writes
#       <dir>/index.json: one entry per video, in posting order, with its label, caption,
#       file, length in seconds and the moments listed under it
#   qa-evidence.sh sheet <video> [sheets]
#       writes contact sheets of the video, 12 time-stamped frames each, evenly spread
#       over its length, and prints their paths; [sheets] defaults to 2
#   qa-evidence.sh frame <video> <seconds> [<seconds> <seconds>]
#       writes the full-size frame the video shows at that second and prints its path;
#       two or three seconds give one picture with those frames side by side
#   qa-evidence.sh strip <video> <from> <to>
#       writes sheets of every distinct frame between those seconds, for a state too short
#       to land on a contact sheet; keep the window to a few seconds
#   qa-evidence.sh moments <pr> <name>
#       prints the moment lines of client/qa-recordings/<pr>/qa-<pr>-<name>.json, to go
#       under that video's caption in the recordings comment
#
# A video posted again under the same label replaces the earlier one in the index.
#
# The recordings hold a frame only when the screen changes. Every command first spreads
# them to 10 frames a second, so a second names the picture on screen at that time.

set -eu

repo=TIP-Global-Health/eheza-app
cmd=${1:-}
shift || true
# Each tile carries the second it was on screen.
stamp="drawtext=text='%{pts\:hms}':x=6:y=6:fontsize=22:fontcolor=white:box=1:boxcolor=black@0.75:boxborderw=4"

case "$cmd" in
  fetch)
    pr=${1:?usage: $0 fetch <pr> <dir>}
    dir=${2:?usage: $0 fetch <pr> <dir>}
    mkdir -p "$dir"
    gh api --paginate "repos/$repo/issues/$pr/comments" | jq -s 'add' >"$dir/comments.json"
    # A caption is "**<label>:** <text>"; its moments are "- m:ss — <text>" lines, and
    # its video the first attachment link after it.
    python3 -I - "$dir" <<'PY'
import json, re, sys
from pathlib import Path

out = Path(sys.argv[1])
caption = re.compile(r'^\*\*(.+?):\*\*\s*(.*)$')
moment = re.compile(r'^[-*]\s*(\d+):(\d\d)\s*[—–-]\s*(.+)$')
asset = re.compile(r'https://github\.com/user-attachments/assets/[0-9a-f-]+')
videos = {}
for comment in json.loads((out / 'comments.json').read_text()):
    current = None
    for line in comment['body'].splitlines():
        line = line.strip()
        found = caption.match(line)
        if found:
            current = {'label': found.group(1), 'caption': found.group(2), 'moments': [],
                       'comment': comment['id'], 'posted': comment['created_at']}
            continue
        if current is None:
            continue
        found = moment.match(line)
        if found:
            at = int(found.group(1)) * 60 + int(found.group(2))
            current['moments'].append({'at': at, 'text': found.group(3)})
            continue
        found = asset.search(line)
        if found:
            current['url'] = found.group(0)
            videos.pop(current['label'], None)
            videos[current['label']] = current
            current = None
index = []
for n, video in enumerate(videos.values(), 1):
    slug = re.sub(r'[^a-z0-9]+', '-', video['label'].lower()).strip('-')
    video['file'] = str(out / f'{n:02d}-{slug}.mp4')
    index.append(video)
(out / 'index.json').write_text(json.dumps(index, indent=1))
PY
    jq -r '.[] | [.url, .file] | @tsv' "$dir/index.json" | while IFS=$'\t' read -r url file; do
      [ -s "$file" ] || curl -sfL --max-time 300 -o "$file" "$url" || echo "download failed: $url" >&2
    done
    # Lengths come from the files, so a caption cannot claim them.
    tmp=$(mktemp)
    jq -c '.[]' "$dir/index.json" | while IFS= read -r entry; do
      file=$(jq -r .file <<<"$entry")
      seconds=$(ffprobe -v error -show_entries format=duration -of csv=p=0 "$file" 2>/dev/null || echo 0)
      jq -c --argjson s "${seconds:-0}" '. + {seconds: $s}' <<<"$entry"
    done | jq -s . >"$tmp"
    mv "$tmp" "$dir/index.json"
    chmod 644 "$dir/index.json"
    # The comments hold the report too, which a reviewer reads only after the videos.
    rm -f "$dir/comments.json"
    jq -r '.[] | "\(.file | split("/") | last)\t\(.seconds)s\t\(.moments | length) moments\t\(.label): \(.caption)"' "$dir/index.json"
    ;;

  sheet)
    video=${1:?usage: $0 sheet <video> [sheets]}
    sheets=${2:-2}
    seconds=$(ffprobe -v error -show_entries format=duration -of csv=p=0 "$video")
    # 12 frames a sheet: 4 across at 400 px, which a reader can still follow.
    every=$(awk -v s="$seconds" -v n="$sheets" 'BEGIN { x = int(s * 10 / (n * 12) + 0.5); if (x < 5) x = 5; print x }')
    base=${video%.mp4}
    rm -f "$base"-sheet-*.png
    ffmpeg -y -loglevel error -i "$video" -vf \
      "fps=10,select='not(mod(n\,$every))',scale=400:-1,$stamp,tile=4x3:padding=4:color=white" \
      -fps_mode vfr "$base-sheet-%02d.png"
    echo "one frame every $(awk -v e="$every" 'BEGIN { printf "%.1f", e / 10 }')s of ${seconds}s"
    ls "$base"-sheet-*.png
    ;;

  frame)
    video=${1:?usage: $0 frame <video> <seconds> [<seconds> <seconds>]}
    : "${2:?usage: $0 frame <video> <seconds> [<seconds> <seconds>]}"
    shift
    parts=()
    for at in "$@"; do
      png="${video%.mp4}-at-$at.png"
      ffmpeg -y -loglevel error -i "$video" -vf "fps=10,$stamp" -ss "$at" -frames:v 1 "$png"
      parts+=("$png")
    done
    if [ ${#parts[@]} -gt 1 ]; then
      png="${video%.mp4}-at-$(IFS=_; echo "$*").png"
      inputs=()
      for part in "${parts[@]}"; do inputs+=(-i "$part"); done
      ffmpeg -y -loglevel error "${inputs[@]}" -filter_complex "hstack=inputs=${#parts[@]}" "$png"
      rm -f "${parts[@]}"
    fi
    echo "$png"
    ;;

  strip)
    video=${1:?usage: $0 strip <video> <from> <to>}
    from=${2:?usage: $0 strip <video> <from> <to>}
    to=${3:?usage: $0 strip <video> <from> <to>}
    base="${video%.mp4}-strip-$from-$to"
    rm -f "$base"-*.png
    # mpdecimate drops a frame that repeats the one before it, so each tile is a new picture.
    ffmpeg -y -loglevel error -i "$video" -vf \
      "fps=10,select='between(t\,$from\,$to)',mpdecimate,scale=400:-1,$stamp,tile=4x3:padding=4:color=white" \
      -fps_mode vfr "$base-%02d.png"
    ls "$base"-*.png
    ;;

  moments)
    pr=${1:?usage: $0 moments <pr> <name>}
    name=${2:?usage: $0 moments <pr> <name>}
    client=$(cd "$(dirname "$0")/../../../../client" && pwd)
    jq -r '.moments[] | "- \(.at / 60 | floor):\(.at % 60 | floor | tostring | if length < 2 then "0" + . else . end) — \(.label)"' \
      "$client/qa-recordings/$pr/qa-$pr-$name.json"
    ;;

  *)
    sed -n '2,24p' "$0" >&2
    exit 1
    ;;
esac

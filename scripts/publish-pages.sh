#!/usr/bin/env bash
# scripts/publish-pages.sh — выложить витрину _site/ в ветку gh-pages.
#
#   make pages            # сначала собрать _site/
#   make pages-publish    # или scripts/publish-pages.sh [удалённый-репозиторий]
#
# Ветка gh-pages хранит только содержимое _site/ — без исходников. Коммит
# собирается через отдельный индекс git, поэтому рабочая копия и текущая
# ветка не трогаются. Каждая выкладка — новый коммит поверх прежнего
# gh-pages; автор — из настроек git (user.name, user.email). В сообщении
# коммита — ревизия исходников, из которой собрана витрина.
#
# Один раз после первой выкладки: на GitHub, Settings → Pages → Build and
# deployment → Source: Deploy from a branch, ветка gh-pages, каталог / (root).
set -euo pipefail
cd "$(dirname "$0")/.."
remote="${1:-origin}"
branch=gh-pages

[ -f _site/index.html ] && [ -f _site/runs/index.json ] || {
  echo "нет _site/ — сначала make pages" >&2; exit 1; }

rev=$(git rev-parse --short HEAD)
dirty=""
git diff --quiet HEAD -- viewer pages scripts/make-pages.lisp || dirty=" (с незакоммиченными правками)"

# Прежний gh-pages с удалённого репозитория, если он там есть: новый коммит
# встаёт поверх, и отправка идёт без --force.
parent=()
if git fetch --quiet --depth=1 "$remote" "$branch" 2>/dev/null; then
  parent=(-p FETCH_HEAD)
fi

index=$(mktemp)
trap 'rm -f "$index"' EXIT
rm -f "$index"
GIT_INDEX_FILE="$index" git --work-tree=_site add -A .
tree=$(GIT_INDEX_FILE="$index" git write-tree)

if [ ${#parent[@]} -gt 0 ] && [ "$(git rev-parse FETCH_HEAD^{tree})" = "$tree" ]; then
  echo "gh-pages уже совпадает с _site/ — выкладывать нечего"
  exit 0
fi

commit=$(git commit-tree "$tree" "${parent[@]}" -m "Витрина из $rev$dirty")
git push "$remote" "$commit:refs/heads/$branch"
echo "выложено: $branch ← $commit (исходники $rev$dirty)"

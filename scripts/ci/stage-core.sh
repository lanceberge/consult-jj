set -eu

mkdir "$1"
cp ./*.el extensions/consult-jj-*.el "$1/"

#!/usr/bin/env nu
# Download EEBO-TCP Phase I (public domain since 2015; TEI P3 XML) from the
# Oxford University Research Archive into corpora/eebo-tcp1/, and record the
# SHA-256 of every zip in research/eebo-tcp1.sha256. If that file already
# exists, the downloads are checked against it instead.

const object = "https://ora.ox.ac.uk/objects/uuid:ad7da8fc-cd8e-4637-8b7c-99498436dbaa/files"
const files = {
  "2001": m0c6e4a2e57e839f644877b00ca948e09
  "2002": me68b0ae9f094b156be4f7ab64ca923e7
  "2003": me82c6a4e55b579471a1cf4385735f074
  "2004": mfd7f90b07ef0af3356e4076941a3d2dc
  "2005": m6d37c49cbf0f139ee0f43c22cd3baed9
  "2006": mac8364cdac2acc34ba94c9f799de486c
  "2007": ma090134676af9d5f743a62d609a717fc
  "2008": mfa33715c5dcc1c0af024480a5a75a652
  "2009": mbb841a2f6512940a3b821cedc2516064
}

def main [] {
  cd ($env.FILE_PWD | path dirname)
  let dir = "corpora/eebo-tcp1"
  mkdir $dir
  let sums = "research/eebo-tcp1.sha256"
  let known = if ($sums | path exists) {
    open --raw $sums | lines | parse "{hash}  {file}"
  } else { [] }
  mut lines = []
  for batch in ($files | transpose name id) {
    let zip = $"($dir)/($batch.name).zip"
    if not ($zip | path exists) {
      print $"downloading ($batch.name)"
      ^curl -L --fail --progress-bar -o $zip $"($object)/($batch.id)"
    }
    let h = open --raw $zip | hash sha256
    let want = $known | where file == $"($batch.name).zip" | get -o hash.0
    if $want != null and $want != $h {
      error make { msg: $"($zip): checksum ($h) does not match recorded ($want)" }
    }
    $lines = ($lines | append $"($h)  ($batch.name).zip")
    if not ($"($dir)/($batch.name)" | path exists) {
      ^unzip -q -o $zip -d $"($dir)/($batch.name)"
    }
  }
  if ($known | is-empty) { $lines | str join "\n" | $in + "\n" | save -f $sums }
  print $"(glob $"($dir)/**/*.xml" | length) XML files in ($dir)"
}

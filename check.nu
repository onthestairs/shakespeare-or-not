#!/usr/bin/env nu
# Integrity check for the patch history, independent of folio: hashes are
# computed by nushell, patches are replayed by GNU patch. Run locally or in CI:
#
#   nu check.nu                      verify the ledger, patches and arguments
#   nu check.nu --against origin/main  also require that ref's ledger to be a
#                                    prefix of ours (nothing rewritten)

def pad [n: int, width: int] {
  $n | into string | fill --alignment right --character '0' --width $width
}

def patch-path [arg: int, seq: int] {
  $"patches/(pad $arg 3)/(pad $seq 4).patch"
}

def header [path: string, key: string] {
  open --raw $path | lines | take until {|l| $l == "" }
  | where {|l| $l | str starts-with $"($key): " }
  | first | str substring (($key | str length) + 2)..
}

def main [--against: string] {
  cd $env.FILE_PWD
  mut errors = []

  let ledger = if ("patches/LEDGER" | path exists) {
    open --raw patches/LEDGER | lines
    | where {|l| ($l | str length) > 0 and not ($l | str starts-with "#") }
    | parse "{entry} {arg} {seq} {hash} {chain}"
    | update entry { into int } | update arg { into int } | update seq { into int }
  } else { [] }

  # The hash chain.
  mut prev = "genesis"
  for row in ($ledger | enumerate) {
    let e = $row.item
    if $e.entry != ($row.index + 1) {
      $errors = ($errors | append $"ledger entry ($row.index + 1) is numbered ($e.entry)")
    }
    let want = $"($prev) ($e.entry) ($e.arg) ($e.seq) ($e.hash)" | hash sha256
    if $want != $e.chain {
      $errors = ($errors | append $"ledger chain broken at entry ($e.entry)")
    }
    $prev = $e.chain
  }

  # Ledger entries and patch files correspond one-to-one.
  let listed = $ledger | each {|e| patch-path $e.arg $e.seq }
  let on_disk = glob patches/*/*.patch | each {|p| $p | path relative-to $env.FILE_PWD }
  for p in ($on_disk | where {|p| $p not-in $listed }) {
    $errors = ($errors | append $"($p) is not in the ledger")
  }

  # Replay each argument with GNU patch.
  let tmp = mktemp -d
  for group in ($ledger | group-by arg | transpose arg entries) {
    let arg = $group.arg | into int
    let entries = $group.entries | sort-by seq
    let work = $"($tmp)/(pad $arg 3).txt"
    "" | save -f $work
    mut ok = true
    for e in ($entries | enumerate) {
      let p = patch-path $arg $e.item.seq
      if $e.item.seq != ($e.index + 1) {
        $errors = ($errors | append $"argument ($arg): sequence ($e.item.seq) out of order")
      }
      if not ($p | path exists) {
        $errors = ($errors | append $"($p) is missing")
        $ok = false
        break
      }
      if (open --raw $p | hash sha256) != $e.item.hash {
        $errors = ($errors | append $"($p) has been altered since it was recorded")
        $ok = false
        break
      }
      let r = do { ^patch --silent --batch --no-backup-if-mismatch $work $p } | complete
      if $r.exit_code != 0 {
        $errors = ($errors | append $"($p) does not apply: ($r.stdout)($r.stderr)")
        $ok = false
        break
      }
      if $"sha256:(open --raw $work | hash sha256)" != (header $p "Result") {
        $errors = ($errors | append $"($p): replay does not match its Result hash")
        $ok = false
        break
      }
    }
    let file = $"arguments/(pad $arg 3).txt"
    if not ($file | path exists) {
      $errors = ($errors | append $"($file) has recorded history but has been deleted; retract it instead")
    } else if $ok and ((open --raw $file | hash sha256) != (open --raw $work | hash sha256)) {
      $errors = ($errors | append $"($file) has unrecorded edits")
    }
  }
  rm -rf $tmp

  let recorded = $ledger | get -o arg | uniq
  for f in (glob arguments/*.txt | each {|p| $p | path relative-to $env.FILE_PWD }) {
    let n = $f | path parse | get stem | into int
    if $n not-in $recorded {
      $errors = ($errors | append $"($f) has no recorded history")
    }
  }

  # Nothing published may be rewritten.
  if $against != null {
    let old = do { ^git show $"($against):patches/LEDGER" } | complete
    if $old.exit_code != 0 {
      print $"note: ($against) has no ledger; skipping prefix check"
    } else if not (open --raw patches/LEDGER | str starts-with $old.stdout) {
      $errors = ($errors | append $"the ledger at ($against) is not a prefix of the current ledger: history was rewritten")
    }
  }

  if ($errors | is-empty) {
    print $"ok: ($ledger | length) ledger entries, ($ledger | get -o arg | uniq | length) arguments verified"
  } else {
    $errors | each {|e| print -e $"FAIL ($e)" }
    exit 1
  }
}

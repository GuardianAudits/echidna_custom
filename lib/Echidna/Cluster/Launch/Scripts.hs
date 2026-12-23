-- | The shell scripts the launcher runs on the hosts. They only need a POSIX
-- shell and basic tools. Every value comes in as a positional parameter or on
-- standard input; secrets only on standard input, as parameters are visible in
-- the process list.
module Echidna.Cluster.Launch.Scripts where

-- | Facts about a host as key=value lines. @ECHIDNA_LAUNCH_PROC@ stands in for
-- @/proc@ in tests.
-- 1: directory for runs
checkScript :: String
checkScript = unlines
  [ "P=${ECHIDNA_LAUNCH_PROC:-/proc}"
  , "echo \"system=$(uname -s)-$(uname -m)\""
  , "echo \"machine=$(cat \"$P/sys/kernel/random/boot_id\")\""
  , "echo \"cores=$(nproc)\""
  , "echo \"load=$(cut -d' ' -f1 \"$P/loadavg\")\""
  , "awk '/^MemTotal:/{print \"memtotal=\" $2} /^MemAvailable:/{print \"memfree=\" $2}' \"$P/meminfo\""
  , "d=$1; case $d in /*) ;; *) d=$HOME/$d ;; esac"
  , "while [ ! -d \"$d\" ]; do d=$(dirname \"$d\"); done"
  , "echo \"disk=$(df -Pk \"$d\" | awk 'NR==2{print $4}')\""
  , "l=$HOME/.echidna-cluster.lock"
  , "if [ -d \"$l\" ]; then echo \"lock=$(head -c 200 \"$l/run\" 2>/dev/null)\"; fi"
  , "for t in tar gzip sha256sum awk sed find; do command -v $t >/dev/null || echo \"missing=$t\"; done"
  , "own=; [ \"$(cat \"$P/sys/kernel/random/boot_id\")\" = \"$2\" ] && own=$3"
  , "ps -eo pid=,comm= | awk -v own=\"$own\" '$1 != own && $2 ~ /^(echidna|medusa|hevm|halmos|kontrol|kore-rpc|certora)/ && $2 !~ /-hub$/ {print \"busy=\" $2}' | sort -u"
  , "echo done=1"
  ]

-- | 1: run. Exits with 3 if another run has the host.
lockScript :: String
lockScript = unlines
  [ "l=$HOME/.echidna-cluster.lock"
  , "mkdir \"$l\" 2>/dev/null || { echo \"locked by run $(cat \"$l/run\" 2>/dev/null)\" >&2; exit 3; }"
  , "printf '%s\\n' \"$1\" > \"$l/run\""
  ]

-- | 1: run. Leaves the lock of another run alone.
unlockScript :: String
unlockScript = unlines
  [ "l=$HOME/.echidna-cluster.lock"
  , "[ -d \"$l\" ] || exit 0"
  , "[ \"$(cat \"$l/run\" 2>/dev/null)\" = \"$1\" ] || exit 0"
  , "rm -f \"$l/run\" && rmdir \"$l\""
  ]

-- | Runs on the launcher. Copies the suite and the binary into a bundle.
-- 1: suite directory, 2: bundle directory, 3: Echidna's executable
collectScript :: String
collectScript = unlines
  [ "set -e; umask 077"
  , "mkdir -p \"$2/suite\" \"$2/bin\""
  -- .env files hold keys; a suite that needs one gets it from the environment
  , "tar -C \"$1\" --exclude=.git --exclude=.env --exclude='.env.*' --exclude=./crytic-export -cf - . | tar -C \"$2/suite\" -xf -"
  , "chmod -R go= \"$2/suite\""
  , "find \"$2/suite\" -type l | while IFS= read -r f; do case $(readlink \"$f\") in /*) echo \"$f\";; esac; done"
  , "cp \"$3\" \"$2/bin/echidna.bin\""
  , "if libs=$(ldd \"$3\" 2>/dev/null); then"
  -- take its libraries along: the hosts may lack them, as with a Nix build
  , "  mkdir \"$2/bin/lib\" \"$2/bin/ld\""
  , "  printf '%s\\n' \"$libs\" | awk '$2 == \"=>\" && $1 !~ /^\\// && $3 ~ /^\\// {print $3}' | while IFS= read -r f; do cp -L \"$f\" \"$2/bin/lib/\"; done"
  , "  cp -L \"$(printf '%s\\n' \"$libs\" | awk '$1 ~ /^\\// {print $1; exit}')\" \"$2/bin/ld/echidna\""
  , "  chmod -R u+w \"$2/bin\"; chmod u+x \"$2/bin/ld/echidna\""
  , "  printf '%s\\n' '#!/bin/sh' 'd=$(dirname \"$0\")' 'exec \"$d/ld/echidna\" --library-path \"$d/lib\" \"$d/echidna.bin\" \"$@\"' > \"$2/bin/echidna\""
  , "  chmod u+x \"$2/bin/echidna\""
  , "else mv \"$2/bin/echidna.bin\" \"$2/bin/echidna\""
  , "fi"
  ]

-- | The commit of a checkout. Reads only.
-- 1: suite directory
commitScript :: String
commitScript = unlines
  [ "cd \"$1\" && export GIT_OPTIONAL_LOCKS=0 && c=$(git rev-parse --verify -q HEAD) || exit 1"
  , "if [ -n \"$(git status --porcelain --untracked-files=no)\" ]; then echo \"$c with changes\"; else echo \"$c\"; fi"
  ]

-- | Export a commit of the suite, without touching the checkout: tracked files
-- come from the commit, and what git ignores (dependencies, build caches) from
-- the checkout. Submodules are treated in the same way. Prints the commit.
-- 1: suite directory, 2: commit or name, 3: directory to create
exportScript :: String
exportScript = unlines
  [ "set -e; umask 077; export GIT_OPTIONAL_LOCKS=0"
  , "top=$(git -C \"$1\" rev-parse --show-toplevel 2>/dev/null) || { echo 'the suite is not a git checkout' >&2; exit 2; }"
  , "[ \"$(cd \"$top\" && pwd -P)\" = \"$(cd \"$1\" && pwd -P)\" ] || { echo 'the suite is not at the top of its git checkout' >&2; exit 2; }"
  , "[ -z \"$(git -C \"$1\" status --porcelain --untracked-files=no)\" ] || { echo 'the checkout has uncommitted changes' >&2; exit 2; }"
  , "c=$(git -C \"$1\" rev-parse --verify -q --end-of-options \"$2^{commit}\") || { echo \"the checkout has no commit $2\" >&2; exit 2; }"
  , "mkdir \"$3\"; index=$3.index; list=$3.list; trap 'rm -f \"$index\" \"$list\"' EXIT"
  , "tar -C \"$1\" --exclude=.git --exclude=.env --exclude='.env.*' --exclude=./crytic-export -cf - . | tar -C \"$3\" -xf -"
  , "export_tree() {"
  , "  git -C \"$1\" ls-files -z > \"$list\"; git -C \"$1\" ls-files -o --exclude-standard -z >> \"$list\""
  -- a submodule is listed as well, but is a directory
  , "  (cd \"$3\" && xargs -0 -r sh -c 'for f; do [ -d \"$f\" ] && [ ! -L \"$f\" ] || rm -f -- \"$f\"; done' sh < \"$list\")"
  , "  rm -f \"$index\"; GIT_INDEX_FILE=$index git -C \"$1\" read-tree \"$2\""
  , "  GIT_INDEX_FILE=$index git -C \"$1\" checkout-index -a -f --prefix=\"$3/\""
  , "  git -C \"$1\" ls-tree -r \"$2\" | awk '$1 == \"160000\" {sub(/^[^\\t]*\\t/, \"\"); print}' > \"$3/.submodules\""
  , "  while IFS= read -r m; do"
  -- one that was never checked out was not needed before either
  , "    [ -e \"$1/$m/.git\" ] || { echo \"warning: the submodule $m is not checked out\" >&2; continue; }"
  , "    s=$(git -C \"$1\" rev-parse \"$2:$m\")"
  , "    git -C \"$1/$m\" cat-file -e \"$s^{commit}\" 2>/dev/null || { echo \"the submodule $m does not have commit $s, fetch it first\" >&2; exit 2; }"
  , "    mkdir -p \"$3/$m\"; (export_tree \"$1/$m\" \"$s\" \"$3/$m\") || exit 2"
  , "  done < \"$3/.submodules\""
  , "  rm -f \"$3/.submodules\""
  , "}"
  , "export_tree \"$1\" \"$c\" \"$3\""
  , "echo \"$c\""
  ]

-- | Runs on the launcher, after the compilation. Prints the bundle's digest.
-- 1: bundle directory, 2: archive to write
sealScript :: String
sealScript = unlines
  [ "set -e; umask 077; cd \"$1\""
  , "chmod -R go= suite"
  , "find . -type f ! -name FILES.sha256 -print0 | LC_ALL=C sort -z | xargs -0 sha256sum > FILES.sha256"
  , "tar -cf - . | gzip -1 > \"$2\""
  , "sha256sum FILES.sha256 | cut -d' ' -f1"
  ]

-- | Unpack the bundle from standard input into a new directory, verify it, and
-- point the compiler output, which has absolute paths, at the copy. The last
-- line of the output is the directory.
-- 1: directory, 2: digest of the bundle, 3: suite directory on the launcher
unpackScript :: String
unpackScript = unlines
  [ "set -e; umask 077"
  , "d=$1; case $d in /*) ;; *) d=$HOME/$d ;; esac"
  , "mkdir -p \"$(dirname \"$d\")\"; mkdir \"$d\"; cd \"$d\""
  , "trap 'cd /; rm -rf \"$d\"' EXIT"
  , "tar -xzf -"
  , "[ \"$(sha256sum FILES.sha256 | cut -d' ' -f1)\" = \"$2\" ] || { echo 'the copied file list differs' >&2; exit 4; }"
  , "sha256sum -c --quiet FILES.sha256 >&2 || { echo 'the copied files differ' >&2; exit 4; }"
  , "[ \"$(find . -type f ! -name FILES.sha256 | wc -l)\" -eq \"$(wc -l < FILES.sha256)\" ] || { echo 'the copy has extra files' >&2; exit 4; }"
  , "from=$(printf '%s/' \"$3\" | sed 's/[.]/\\\\./g')"
  , "grep -rlF --include='*.json' -- \"$3/\" suite | while IFS= read -r f; do sed -i \"s#$from#$d/suite/#g\" \"$f\"; done"
  , "while IFS= read -r f; do [ -f \"suite/$f\" ] || { echo \"the source file $f is missing\" >&2; exit 4; }; done < SOURCES"
  , "bin/echidna --version >&2"
  , "trap - EXIT"
  , "pwd"
  ]

-- | Start a script detached from this session. Reads the token (one line) and
-- the environment file from standard input.
-- 1: directory, 2: unit name, 3: memory cap, 4: run.sh, 5: section.json, 6: run
startScript :: String
startScript = unlines
  [ "set -e; umask 077; cd \"$1\""
  , "IFS= read -r t; printf '%s\\n' \"$t\" > token; cat > env"
  , "printf '%s' \"$4\" > run.sh; printf '%s' \"$5\" > section.json; printf '%s\\n' \"$6\" > run-id"
  , "rm -f exit; [ -e started ] || { touch started; sleep 0.01; }"
  , detach "\"$1\"" "\"$2\"" "\"$3\"" ""
  ]

-- | Run @run.sh@ of a directory under systemd if possible, else in tmux, else
-- with nohup. Only systemd can cap the memory. A stop sends the interrupt to
-- the script alone, which passes it on.
detach :: String -> String -> String -> String -> String
detach dir unit mem extra = unlines
  [ "if [ \"$(id -u)\" = 0 ] && [ -d /run/systemd/system ] && command -v systemd-run >/dev/null; then"
  , "  echo systemd > detach"
  , "  systemd-run -q --unit=" <> unit <> " -p MemoryMax=" <> mem <> " -p MemorySwapMax=0 -p KillMode=mixed -p KillSignal=SIGINT \\"
  , "    -p TimeoutStopSec=1800 " <> extra <> " --setenv=HOME=\"$HOME\" --setenv=PATH=\"$PATH\" ${SSH_AUTH_SOCK:+--setenv=SSH_AUTH_SOCK=\"$SSH_AUTH_SOCK\"} -- sh " <> dir <> "/run.sh </dev/null"
  , "elif command -v tmux >/dev/null; then"
  , "  echo tmux > detach; tmux new-session -d -s " <> unit <> " \"exec sh '\"" <> dir <> "\"/run.sh'\""
  , "else"
  , "  echo nohup > detach; setsid nohup sh " <> dir <> "/run.sh </dev/null >/dev/null 2>&1 &"
  , "fi"
  ]

-- | The process of a shard: Echidna, with the interrupt passed on to it and
-- its exit code kept.
shardScript :: [String] -> String
shardScript args = unlines
  [ "cd \"$(dirname \"$0\")\" || exit 1"
  , "umask 077; echo $$ > pid"
  , "set -a; . ./env; set +a"
  , "cd suite"
  , "../bin/echidna " <> unwords (map shellQuote args) <> " >> ../log 2>&1 </dev/null &"
  , "p=$!; trap 'kill -INT $p' INT TERM HUP"
  , "wait $p; c=$?"
  , "while kill -0 $p 2>/dev/null; do wait $p; c=$?; done"
  , "echo $c > ../exit"
  , "exit $c"
  ]

-- | State of a shard or of the hub.
-- 1: directory, 2: unit name
probeScript :: String
probeScript = unlines
  [ "cd \"$1\" || exit 5"
  , alive "echo alive=1"
  , "if [ -f exit ]; then echo \"exit=$(cat exit)\"; fi"
  , "grep -a '\\[status\\]' log 2>/dev/null | tail -n 20 | sed 's/^/status=/'"
  , "echo done=1"
  ]

-- | 1: directory. The end of a log, for people.
tailScript :: String
tailScript = "cd \"$1\" && { grep -a 'cluster: ' log | tail -n 3; tail -n 15 log; }"

-- | 1: directory. The breaks an isolated shard stored.
breakLogScript :: String
breakLogScript = "cd \"$1\" && { [ ! -f state/hub.log ] || cat state/hub.log; }"

-- | Interrupt a shard of this run and wait until it saved its results.
-- 1: directory, 2: unit name, 3: run
stopScript :: String
stopScript = unlines
  [ "cd \"$1\" || exit 5"
  , "[ \"$(cat run-id)\" = \"$3\" ] || { echo 'the directory belongs to another run' >&2; exit 6; }"
  , "if [ \"$(cat detach 2>/dev/null)\" = systemd ]; then"
  , "  if systemctl is-active -q \"$2\"; then systemctl stop \"$2\"; fi"
  , "  systemctl reset-failed \"$2\" 2>/dev/null"
  , "else"
  , "  " <> alive "kill -INT \"$p\""
  , "  n=0; while [ $n -lt 1800 ]; do gone=1; " <> alive "gone=0" <> "[ $gone = 1 ] && break; sleep 1; n=$((n+1)); done"
  , "fi"
  , alive "echo 'still running' >&2; exit 7"
  , "rm -f token env"
  , "exit 0"
  ]

-- | What the shard wrote since its start, as an archive.
-- 1: directory
resultsScript :: String
resultsScript = unlines
  [ "cd \"$1\" || exit 5"
  , "{ find suite state -type f -newer started -print0 2>/dev/null; for f in log exit; do [ -f $f ] && printf '%s\\0' $f; done; } | tar -czf - --null -T -"
  ]

-- | Give a shard of the next generation what the last one wrote to its corpus,
-- and the sequences it has to prove again (from standard input).
-- 1: old directory, 2: new directory, 3: corpus directory in the suite, or empty
carryScript :: String
carryScript = unlines
  [ "set -e; umask 077; mkdir -p \"$2/state\"; cat > \"$2/state/recheck.json\""
  , "if [ -n \"$3\" ] && [ -d \"$1/suite/$3\" ]; then"
  , "  mkdir -p \"$2/suite/$3\"; cp -R \"$1/suite/$3/.\" \"$2/suite/$3/\""
  , "fi"
  ]

-- | Remove a copy that was never started.
-- 1: directory
discardScript :: String
discardScript = "[ ! -e \"$1/FILES.sha256\" ] || [ -e \"$1/started\" ] || rm -rf \"$1\""

-- | Run a command if the process of the current directory (in @$1@, unit @$2@)
-- is alive. A process id alone proves nothing, so its command line has to name
-- the directory.
alive :: String -> String
alive action = unlines
  [ "p=$(cat pid 2>/dev/null)"
  , "if [ -n \"$p\" ] && [ -r \"/proc/$p/cmdline\" ] && tr '\\0' ' ' < \"/proc/$p/cmdline\" | grep -qF -- \"$1/run.sh\"; then " <> action <> "; fi"
  ]

-- | One word for a POSIX shell, whatever it contains.
shellQuote :: String -> String
shellQuote s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"

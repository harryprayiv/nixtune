# The body of nixtune-volume. volume.nix puts the settings in front of
# this text (the variables named in the next block) and wraps the whole
# in writeShellApplication, which adds the shebang, `set -euo pipefail`
# and the PATH. volume.nix also says why the helper exists; this file
# says how the level is moved.
#
# Settings, all set before this text runs:
#   card_id     the ALSA card's id, or "" on a host with no hardware control
#   control     the simple mixer control's name, e.g. DAC
#   hardware    1 when the level is the card's own control, 0 when it is
#               MPD's software mixer
#   mpd_port    MPD's port, for the software mixer
#   out_ms      how long the level takes to go down before a change of
#               what is playing
#   in_ms       how long it takes to come back
#   watch       seconds a connection may stay dipped and silent
#   state_dir   where the files below are kept
#
# ============================================================================
# THE LEVEL IS MOVED IN DECIBELS, BY ONE PROCESS
# ============================================================================
#
# Loudness is heard as a ratio. One step of the 0 to 100 scale MPD and
# the page use is not one size: that scale is 10^(dB/60), so 50 to 51 is
# 0.3 dB, 20 to 21 is 1.3 dB, 10 to 11 is 2.5 dB and 5 to 6 is 4.8 dB. A
# level walked through whole numbers of that scale is smooth near the top
# and a staircase at the levels a quiet room is played at. The first
# version of this helper did exactly that.
#
# So nothing here moves the level in those numbers. A request names a
# level on that scale, the helper turns it once into the card's own
# steps (half a decibel each on the DAC2 HD, read from the card), and
# all motion happens in those steps. Every step is the same size to the
# ear wherever on the scale it falls.
#
# One process does all the moving: `nixtune-volume follow`, run by its
# own unit. Requests only write down what is wanted:
#
#   target   the level asked for, in the card's steps
#   gate     open, shut (go quiet for a change of what is playing) or
#            hush (be quiet at once: nothing is playing)
#   moving   exists while there is somewhere to go; a path unit starts
#            the follower when it appears
#   level    where the level is now, written by the follower
#   tune     four numbers the page may set while it runs, on one line:
#            the damper's time and the fade's time (both milliseconds),
#            the fade curve's order (1 to 5) and its pivot (0 to 100).
#            Absent, the settings above and the defaults below are used.
#
# The follower moves the level like a weight on a spring with a damper
# that exactly stops it ringing. Its speed builds from nothing and falls
# away to nothing, and a new target bends the motion it already has
# instead of restarting it. However fast or erratically the target is
# changed, the level cannot do anything sudden: it trails and settles.
# A move asked for by a person is also held under a speed limit, lower
# going up than going down. How long the weight takes is the damper's
# time: the level covers 95% of a move in that long.
#
# The eases around a change of what is playing are fades of a set
# length along a set curve. The curves are the polynomial easings of
# Luis Llamas's Arduino-Easing: an order, 1 linear, 2 quadratic, 3
# cubic, 4 quartic, 5 quintic, where a higher order starts and ends
# more gently and is steeper between. That library offers each order
# three ways, in, out and in-out. Here the three are one curve with a
# pivot, the point along the fade where easing in turns into easing
# out: 100 is ease in, 50 is in-out, 0 is ease out, and everything
# between is there too. Before the pivot p the curve is p*(x/p)^n, and
# after it 1 - (1-p)*((1-x)/(1-p))^n. It is applied to the level in
# decibels, so order 1 is an even fade to the ear.
#
# Going quiet does not travel to silence step by step. The level goes
# down 48 dB from where it was, which is inaudible against what was
# playing, and is then muted. Coming back it starts 48 dB under where it
# is going. Levels more than 72 dB down are not travelled through at
# all when a person turns the level up from nothing.
#
# A card whose control has no plain decibel scale, and the software
# mixer, are moved in whole numbers of the 0 to 100 scale, because
# there is nothing finer to move them in.

cd "$state_dir"

# How the weight behaves. Stiffness is in tenths of a radian a second:
# the level covers 95% of a move in about 4.7 divided by that many
# seconds. Speed limits are in hundredths of a decibel a second.
user_w=35
order_default=3
pivot_default=50
up_cdb=2400
down_cdb=6000
span_cdb=4800
floor_cdb=7200
# The same limits for a mixer moved in whole percent, in thousandths of
# a step a second.
up_pct=14000
down_pct=30000

card=""
if [ "$hardware" = 1 ]; then
  # amixer wants the card's index. Resolving it from /proc/asound/cards
  # rather than passing the id to -c, which only resolves through
  # alsa-lib's config and reports a missing control device as an
  # invalid card number.
  card=$(awk -v id="$card_id" '$0 ~ "\\[" id "[ ]*\\]" { print $1; exit }' /proc/asound/cards)
  if [ -z "$card" ]; then
    echo "err no card called $card_id"
    exit 1
  fi
fi

# What the level is moved in. decibel=1: the card's raw steps, each
# step_c hundredths of a decibel, from lo (mute) to hi. decibel=0: whole
# percent, 0 to 100.
decibel=0
lo=0
hi=100
step_c=0
sentinel=1

calibrate() {
  local limits scale
  if [ "$hardware" != 1 ]; then
    return 0
  fi
  limits=$(amixer -c "$card" sget "$control" 2>/dev/null | awk '/Limits:/ { for (i = 1; i < NF; i++) if ($i == "Playback") { print $(i + 1), $(i + 3); exit } }')
  scale=$(amixer -c "$card" cget "name='$control Playback Volume'" 2>/dev/null | awk '/dBscale-min=.*step=.*mute=/ { s = $0; sub(/.*step=/, "", s); st = s; sub(/dB.*/, "", st); m = s; sub(/.*mute=/, "", m); printf "%d %d\n", st * 100 + 0.5, m + 0; exit }')
  case "$limits $scale" in
    *[!0-9\ ]*) return 0 ;;
  esac
  # shellcheck disable=SC2086
  set -- $limits $scale
  if [ "$#" -ne 4 ]; then
    return 0
  fi
  # Under 24 dB of range ALSA maps the percentage in a straight line,
  # and whole percent is then as fine as the card is.
  if [ "$3" -gt 0 ] && [ $((($2 - $1) * $3)) -gt 2400 ]; then
    lo=$1
    hi=$2
    step_c=$3
    sentinel=$4
    decibel=1
  fi
}

# A level on MPD's 0 to 100 scale, as the step it is nearest to. The
# scale is ALSA's normalized mapping, the one MPD reports the level in.
to_units() {
  if [ "$decibel" = 1 ]; then
    awk -v p="$1" -v lo="$lo" -v hi="$hi" -v sc="$step_c" -v mute="$sentinel" 'BEGIN {
      if (p <= 0) { print lo; exit }
      n = p / 100
      if (mute != 1) { mn = 10 ^ (-((hi - lo) * sc / 100) / 60); n = n * (1 - mn) + mn }
      u = hi + (60 * log(n) / log(10)) / (sc / 100)
      u = int(u + 0.5)
      if (u < lo) u = lo
      if (u > hi) u = hi
      print u
    }'
  else
    printf '%s\n' "$1"
  fi
}

units_get() {
  if [ "$decibel" = 1 ]; then
    amixer -c "$card" sget "$control" 2>/dev/null | awk '/: Playback [0-9]+ \[/ { for (i = 1; i < NF; i++) if ($i == "Playback") { print $(i + 1); exit } }'
  elif [ "$hardware" = 1 ]; then
    amixer -M -c "$card" sget "$control" 2>/dev/null | awk -F'[][%]' '/%/ { print $2; exit }'
  else
    mpc --host 127.0.0.1 --port "$mpd_port" volume 2>/dev/null | awk -F'[:% ]+' '/^volume/ && $2 ~ /^[0-9]+$/ { print $2; exit }'
  fi
}

units_set() {
  if [ "$decibel" = 1 ]; then
    amixer -c "$card" sset "$control" "$1" >/dev/null 2>&1
  elif [ "$hardware" = 1 ]; then
    amixer -M -c "$card" sset "$control" "$1%" >/dev/null 2>&1
  else
    mpc --host 127.0.0.1 --port "$mpd_port" volume "$1" >/dev/null 2>&1
  fi
}

# Run one of the functions below with the lock held. Each call opens the
# lock file afresh, so a lock is never inherited by a background job.
locked() {
  (
    flock 9
    "$@"
  ) 9>>lock
}

# One line of a file, or the second argument when it is not there.
slurp() {
  local v=""
  if [ -r "$1" ]; then
    read -r v < "$1" || true
  fi
  printf '%s\n' "${v:-$2}"
}

# Milliseconds, from the shell's own clock.
clock_ms() {
  local t=${EPOCHREALTIME/[.,]/}
  printf '%s\n' "$((t / 1000))"
}

# ---------------------------------------------------------------------------
# What a request writes down
# ---------------------------------------------------------------------------

want_level() {
  printf '%s\n' "$1" > target
  : > moving
}

# Going quiet. The level to come back to is the one asked for, unless
# nothing has asked yet or something else (AirPlay, a knob) has moved
# the card since: then it is where the card is now.
want_quiet() {
  local now
  if [ "$(slurp gate open)" = open ] && [ ! -e moving ]; then
    now=$(units_get)
    case "$now" in
      "" | *[!0-9]*)
        if [ ! -s target ]; then
          return 1
        fi
        ;;
      *) printf '%s\n' "$now" > target ;;
    esac
  fi
  printf '%s\n' "$1" > gate
  : > moving
}

want_back() {
  printf 'open\n' > gate
  : > moving
}

# The follower is at rest. If what is wanted is still what it rested
# on, there is nowhere to go and it may stop.
may_stop() {
  if [ "$(slurp target "")" = "$1" ] && [ "$(slurp gate open)" = "$2" ]; then
    rm -f moving
    return 0
  fi
  return 1
}

# ---------------------------------------------------------------------------
# The follower
# ---------------------------------------------------------------------------

follow() {
  local span floor up down
  local u pos vel=0 last tgt gate seen=open mode=user quiet=0
  local now before dt goal g w d acc rest=0
  local tune tuned="?" damp_ms fade_out fade_in order pivot w_user=$user_w
  local t0=0 from=0 dur=1 x i f
  local -a curve=()

  calibrate
  if [ "$decibel" = 1 ]; then
    span=$((span_cdb / step_c))
    floor=$((hi - floor_cdb / step_c))
    up=$((up_cdb * 1000 / step_c))
    down=$((down_cdb * 1000 / step_c))
  else
    span=$((hi - lo))
    floor=$lo
    up=$up_pct
    down=$down_pct
  fi
  if [ "$floor" -lt "$lo" ]; then
    floor=$lo
  fi
  u=$(units_get)
  case "$u" in
    "" | *[!0-9]*) u=$lo ;;
  esac
  pos=$((u * 1000))
  last=$u
  printf '%s\n' "$u" > level
  before=$(clock_ms)

  while true; do
    tgt=$(slurp target "$last")
    gate=$(slurp gate open)
    case "$tgt" in
      "" | *[!0-9]*) tgt=$last ;;
    esac
    # The page's settings, taken up when they change.
    tune=$(slurp tune "")
    if [ "$tune" != "$tuned" ]; then
      tuned=$tune
      # shellcheck disable=SC2086
      set -- $tune
      case "${1:-}${2:-}${3:-}${4:-}" in
        "" | *[!0-9]*) set -- ;;
      esac
      if [ "$#" -eq 4 ]; then
        damp_ms=$1
        fade_out=$2
        fade_in=$2
        order=$3
        pivot=$4
      else
        damp_ms=$((47400 / user_w))
        fade_out=$out_ms
        fade_in=$in_ms
        order=$order_default
        pivot=$pivot_default
      fi
      if [ "$damp_ms" -lt 200 ]; then damp_ms=200; fi
      if [ "$fade_out" -lt 60 ]; then fade_out=60; fi
      if [ "$fade_in" -lt 60 ]; then fade_in=60; fi
      if [ "$order" -lt 1 ]; then order=1; fi
      if [ "$order" -gt 5 ]; then order=5; fi
      if [ "$pivot" -gt 100 ]; then pivot=100; fi
      w_user=$((47400 / damp_ms))
      if [ "$w_user" -lt 5 ]; then w_user=5; fi
      # The curve, as 51 values in thousandths.
      mapfile -t curve < <(awk -v n="$order" -v pv="$pivot" 'BEGIN {
        p = pv / 100
        for (k = 0; k <= 50; k++) {
          x = k / 50
          if (p <= 0) y = 1 - (1 - x) ^ n
          else if (p >= 1) y = x ^ n
          else if (x < p) y = p * (x / p) ^ n
          else y = 1 - (1 - p) * ((1 - x) / (1 - p)) ^ n
          printf "%d\n", y * 1000 + 0.5
        }
      }')
    fi

    now=$(clock_ms)
    dt=$((now - before))
    before=$now
    if [ "$dt" -lt 1 ]; then dt=1; fi
    # A tick after a rest is the length of the rest, not of a step.
    if [ "$dt" -gt 30 ] || [ "$rest" -gt 0 ]; then dt=20; fi

    if [ "$gate" != "$seen" ]; then
      case "$gate" in
        shut)
          mode=dip
          quiet=$(((pos + 500) / 1000 - span))
          if [ "$quiet" -lt "$lo" ]; then quiet=$lo; fi
          t0=$now
          from=$pos
          dur=$fade_out
          ;;
        hush)
          mode=dip
          quiet=$lo
          pos=$((lo * 1000))
          vel=0
          ;;
        *)
          mode=rise
          t0=$now
          from=$pos
          dur=$fade_in
          ;;
      esac
      seen=$gate
    fi

    if [ "$mode" = dip ]; then goal=$quiet; else goal=$tgt; fi
    w=$w_user
    g=$((goal * 1000))

    if [ "$mode" != dip ] && [ "$g" -gt "$pos" ]; then
      if [ "$pos" -le $((lo * 1000)) ]; then
        # Up from muted: this is a rise, from 48 dB under the goal.
        mode=rise
        pos=$(((goal - span) * 1000))
        if [ "$pos" -lt $((lo * 1000)) ]; then pos=$((lo * 1000)); fi
        vel=0
        t0=$now
        from=$pos
        dur=$fade_in
      elif [ "$mode" = user ] && [ "$pos" -lt $((floor * 1000)) ]; then
        # Up from under the floor: start at the floor, or at the goal
        # when that is under it too.
        if [ "$g" -lt $((floor * 1000)) ]; then pos=$g; else pos=$((floor * 1000)); fi
        vel=0
      fi
    fi
    if [ "$mode" = user ] && [ "$g" -lt "$pos" ] && [ "$pos" -le $((floor * 1000)) ]; then
      # Down, and already under the floor: nothing left to hear.
      pos=$g
      vel=0
    fi

    if [ "$mode" = user ]; then
      d=$((g - pos))
      acc=$((w * w * d / 100 - 2 * w * vel / 10))
      # A weight does not leap to speed. Gathering speed is held to
      # reaching the limit in half a second; slowing down is not held
      # at all, so the level can always stop where it is going.
      if [ "$acc" -gt 0 ] && [ "$vel" -ge 0 ] && [ "$acc" -gt $((up * 2)) ]; then acc=$((up * 2)); fi
      if [ "$acc" -lt 0 ] && [ "$vel" -le 0 ] && [ "$acc" -lt $((-down * 2)) ]; then acc=$((-down * 2)); fi
      vel=$((vel + acc * dt / 1000))
      if [ "$vel" -gt "$up" ]; then vel=$up; fi
      if [ "$vel" -lt $((-down)) ]; then vel=$((-down)); fi
      pos=$((pos + vel * dt / 1000))
      if { [ "$d" -gt 0 ] && [ "$pos" -gt "$g" ]; } || { [ "$d" -lt 0 ] && [ "$pos" -lt "$g" ]; }; then
        pos=$g
        vel=0
      fi
    else
      # A fade: so far along its time, so far along its curve.
      x=$(((now - t0) * 1000 / dur))
      if [ "$x" -ge 1000 ]; then
        pos=$g
      else
        i=$((x / 20))
        f=$((curve[i] + (curve[i + 1] - curve[i]) * (x % 20) / 20))
        pos=$((from + (g - from) * f / 1000))
      fi
      vel=0
    fi
    d=$((g - pos))
    if [ "$d" -lt 0 ]; then d=$((-d)); fi
    if [ "$mode" = dip ]; then
      if [ "$d" = 0 ]; then
        # Down far enough to be inaudible: mute, and stay there.
        quiet=$lo
        pos=$((lo * 1000))
        vel=0
        d=0
      fi
    elif [ "$mode" = rise ]; then
      if [ "$d" = 0 ]; then mode=user; fi
    elif [ "$d" -lt 300 ] && [ "$vel" -lt 1000 ] && [ "$vel" -gt -1000 ]; then
      pos=$g
      vel=0
      d=0
      mode=user
    fi

    u=$(((pos + 500) / 1000))
    if [ "$u" != "$last" ]; then
      units_set "$u" || true
      last=$u
      printf '%s\n' "$u" > level
    fi

    if [ "$d" = 0 ] && [ "$vel" = 0 ]; then
      rest=$((rest + 1))
      # At rest for two seconds with nothing new asked: stop. The path
      # unit starts another when there is somewhere to go.
      if [ "$rest" -ge 40 ] && locked may_stop "$tgt" "$gate"; then
        return 0
      fi
      sleep 0.05
    else
      rest=0
      sleep 0.015
    fi
  done
}

if [ "${1:-}" = follow ]; then
  follow
  exit 0
fi

# ---------------------------------------------------------------------------
# One connection: a line per request
# ---------------------------------------------------------------------------

calibrate

# Ask for quiet and answer when it is: the page sends its command into
# the silence, so the answer must not come before the level is down.
dip() {
  local n=0 most fade
  # shellcheck disable=SC2046
  set -- "$1" $(slurp tune "")
  fade=${3:-$out_ms}
  case "$fade" in
    "" | *[!0-9]*) fade=$out_ms ;;
  esac
  most=$(((fade + 1500) / 20))
  if ! locked want_quiet "$1"; then
    echo "err level unknown"
    return 0
  fi
  while [ "$n" -lt "$most" ]; do
    if [ "$(slurp level x)" = "$lo" ]; then
      break
    fi
    sleep 0.02
    n=$((n + 1))
  done
  echo "ok dip"
}

rise() {
  locked want_back
  echo "ok rise"
}

# Whether this connection has dipped and not yet asked for the rise. It
# is what the watch below and the way out act on.
mine=0

leave() {
  if [ "$mine" = 1 ]; then
    mine=0
    rise >/dev/null 2>&1 || true
  fi
}
trap leave EXIT

# A line that is not understood is answered and ignored, so a stray
# message cannot move the volume. A dip waits in the background so the
# next request is read while the level is on its way down.
while true; do
  verb=""
  value=""
  rest=""
  if [ "$mine" = 1 ]; then
    status=0
    read -r -t "$watch" verb value rest || status=$?
    if [ "$status" -gt 128 ]; then
      # Dipped, and nothing since. Bring the level back.
      mine=0
      rise >/dev/null
      continue
    elif [ "$status" -ne 0 ]; then
      break
    fi
  else
    read -r verb value rest || break
  fi
  if [ -n "$rest" ] && [ "$verb" != tune ]; then
    echo "err expected: set N, dip, hush, rise or tune"
    continue
  fi
  case "$verb" in
    dip)
      if [ -n "$value" ]; then
        echo "err dip takes nothing"
        continue
      fi
      mine=1
      dip shut &
      ;;
    hush)
      if [ -n "$value" ]; then
        echo "err hush takes nothing"
        continue
      fi
      mine=1
      dip hush &
      ;;
    rise)
      if [ -n "$value" ]; then
        echo "err rise takes nothing"
        continue
      fi
      mine=0
      rise
      ;;
    tune)
      # tune DAMPER_MS FADE_MS ORDER PIVOT, or tune alone to go back to the
      # settings this player was built with.
      if [ -z "$value" ]; then
        rm -f tune
        echo "ok tune"
        continue
      fi
      # shellcheck disable=SC2086
      set -- $value $rest
      case "$#:$value$rest" in
        4:*[!0-9\ ]*) echo "err tune takes four numbers" ;;
        4:*)
          printf '%s %s %s %s\n' "$1" "$2" "$3" "$4" > tune.new
          mv tune.new tune
          echo "ok tune"
          ;;
        *) echo "err tune takes four numbers" ;;
      esac
      ;;
    set)
      case "$value" in
        "" | *[!0-9]*)
          echo "err not a number: $value"
          continue
          ;;
      esac
      if [ "$value" -gt 100 ]; then
        echo "err out of range: $value"
        continue
      fi
      if locked want_level "$(to_units "$value")"; then
        echo "ok $value"
      else
        echo "err could not set the level"
      fi
      ;;
    *)
      echo "err expected: set N, dip, hush, rise or tune"
      ;;
  esac
done

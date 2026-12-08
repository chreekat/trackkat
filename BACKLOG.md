# Backlog

Roughly in order.

1. Once the new tracker has proven itself on the user's camera, make it
   the only one: delete the old one (`TrackKat.Old`, `Test.Old`, and
   `TrackKat.Trackers`, which stands in front of both), the `tracker`
   setting, its **New tracker** checkbox, and tirprobe's `--tracker`. Until
   then the old one is frozen (see Note [The old tracker]), and
   [docs/details.md](docs/details.md) and the README describe it where the
   two differ.
2. Straighten tracking's heuristics, what is left of it (see
   [docs/heuristics.md](docs/heuristics.md), "What comes next"): follow two
   poses with the odds between them, in place of the one sum of doubt;
   carry how sure the pose is from frame to frame, so that how long two
   reflectors are followed is a term and not a rule; then one way of
   remembering, evidence that fades at a stated rate, in place of six.
3. A fleck of light that isn't the clip's, an eighth the size of a
   reflector and moving with the clip (a reflection off glasses, or a
   headset), is taken for a reflector once two of the others run together,
   and tracking leaves its pose for one up to 48 degrees off for most of a
   second (the scorecard's "a fleck by the right reflector as the other two
   run together": 96 frames wrong of 961). With the left and top reflectors
   sharing a blob, the frame's three blobs say more as three reflectors,
   the fleck the right one showing an eighth of itself (5.8 nats for its
   place, less 5.3 for its size; and the shared blob as one reflector,
   14.0), than as what they are (the shared blob as two reflectors, 12.2;
   the fleck a stray, nothing): 2.4 nats a frame, which doubt sums in ten
   frames to the 26 a pose come afresh wants. No frame says otherwise by
   itself. What does is that the fleck was a stray there in every frame
   before: remember strays as sizes are remembered, so that a blob where a
   stray has been says less for a reflector, or follow the second pose
   (see [docs/heuristics.md](docs/heuristics.md), "What comes next").
   Weighing doubt's three blobs as each all of its reflector stops it, but
   then a head looking down, its reflectors in pieces, is corrected onto
   its mirror image (`Test.Clips`).
4. Show why the clip is out of sight in the window, not only the log: the
   Clip light's "Out of sight (3 of 3)" has no room for "too far to the side
   of where you recentered" (`describeWhy`), so it wants a second line or
   the head view's note.
5. Once ignoring still lights has proven itself, make it always on and drop
   the `ignore lights` setting and its checkbox.
6. Split merged blobs of elongated reflectors: `splitMerged` takes each
   reflector for a round disk, but tape on a curved tab shows wider than tall.
   In simulation, looking up 30 degrees while turning, the top reflector runs
   into a lower one, the split is off, and tracking goes 10-20 degrees wrong
   and is lost, for points and tabs alike; round blobs pass the same place.
7. With the top tab bent, as on the user's clip, nodding through where the
   triangle squarely faces the camera has tracking slip 10-20 degrees onto
   another pose that fits, for a quarter second each time the head passes,
   and lose the clip briefly; points, and tabs with the top one unbent, pass.
   It happens in simulation (the clip worn pitched 30 degrees forward, the
   head pitched 20 and glancing) even with the tape drawn exactly as the
   tracker models it, so it is the tracking near the meeting of the poses,
   not the model of the tape. Since poses are chosen by score it slips for
   far fewer frames (the scorecard in `Test.Scorecard` has 10 wrong of 1441
   where it had 175), but it slips. The mirror-image tests in `Test.Clips`
   leave those clips out until it is fixed.
8. On tabs, the clip's lean is more than a hint for the mirror image: it says
   which way the tape faces from the triangle. In simulation, a post 30
   degrees more upright than configured leaves the mirror image uncorrected
   on the user's clip and the scalene one, and with the top tab unbent, the
   pose 3-5 degrees and 10-35 mm off. Estimate it, or ask for it.
9. Ground truth from a webcam: record it alongside the camera and estimate the
   head pose from the face, to check poses, the learned pivot and level, and the
   reflectors' shift.
10. Aim in the window: its curves and smoothing are only in `trackkat.conf`,
    and a binding's `hold` or `double` is typed after it in its list rather
    than chosen.

11. For a second kind of clip (e.g. the side-mounted, LED TrackClip PRO),
    once one is in hand to check against:
    - markers named by place on the clip, told apart by the triangle's
      geometry, not by where they appear in the image (`Model`'s left, right,
      and top);
    - one appearance model per kind of marker (point, tape on a curved tab, LED
      that dims off-axis), used alike by the solver, matching, the still-light
      mask's size rule, and the camera view;
    - the shape estimate as "hold one edge, place the other points";
    - clip presets as data (`clip = trackclip`, `trackclip-pro left`, or
      points and a mounting).
12. Write the settings file as TOML, in sections, once the sections are
    settled. One of them is `[experimental]`, for the feature flags
    (`tracker`, `window`), with a stated contract: its settings may change
    or go away from one version to the next, without the backward
    compatibility the rest of the file keeps. A first guess at the others:
    `[bindings]` (recenter, pause, trim, aim, mark), `[response]`
    (smoothing, steadiness, responsiveness, lean, and the six curves),
    `[aim]` (its curves and smoothing), `[clip]` (its size, ignore lights),
    `[games]` (npclient), `[app]` (updates, startup) and `[window]` (head
    view). Still open: keeping the user's own comments and order when the
    window saves a change, as the file does now; and reading an old
    trackkat.conf once, to write it anew.
13. Whether the camera comes back by itself after the computer sleeps with
    reads that never finish is untested on real hardware: try it.
14. Calibrate now needs 180 degrees of counted turning in its 5 s: check with
    the real camera that an ordinary left-right sweep passes, and if not
    lengthen the sweep or give it its own threshold.

## Low priority

15. Everyday learning takes up as the main axis of turning nearest the
    camera's own up (see Note [Learning up]), so a camera tipped or rolled
    more than 45 degrees, which Calibrate now can still level, has its level
    pulled onto the axis of nods or tilts as turning goes on. Keep the
    calibrated up as the axis to stay nearest, if such cameras turn up.

16. Predict which reflectors are out of sight in tracking: `TrackKat.Visibility`
    says which tape faces away and which the head hides, but in simulation
    leaving those out of matching, and following two reflectors longer while
    the third is predicted hidden, didn't help (see Note [Seeing the
    reflectors]). Try again once merged blobs split well looking up, where it
    made poses wrong less often but lost the clip more.
17. Tune the RTS only if the status line's latency and GC figures show a need.
18. Apply the clip shape estimated from movement (see docs/details.md), once
    it has proven itself on real clips: re-solve its linearization about the
    estimate (it falls short of a far different shape by about a tenth), keep
    it with the calibration, and offer to write it to `clip`.
19. Find the source of the wiggle after a fast head turn (the view overshoots
    and comes back): print, per snap, the overshoot in the raw pose, the fit
    error during it, and the overshoot sent to the game. If the rebound is real
    head motion, consider negative inertia (IBM TrackPoint) to make stops crisp;
    if the fit worsens, the clip's post is swinging.
20. Per-game profiles. Not wanted for now: good defaults instead.
21. The window (880 px tall at 100%) scrolls when the screen is shorter, but
    tabbing to a control scrolled out of sight doesn't scroll it into view.
22. Two identical controllers (e.g. a pair of T.16000Ms for "HOSAS"): they are
    told apart by sorting device paths, so unplugging one renumbers the other.
    Identify each by its USB port, so a binding follows the stick in that
    port. Thrustmaster sticks report no serial number (their instance ids
    end in a port-derived 6&...&0&N), so the port is all there is. The T.16000M's left/right-handed
    switch doesn't change its USB identity, so it doesn't help.
23. Head movements as desktop controls (switching virtual desktops or window
    manager panes), on Linux too.
24. Changing hotkey bindings from two threads at once can apply the older
    settings last. A lock around reading the session's settings and
    rebinding would order them; rare, since each change is one call.
25. A game whose process ID is reused before trackkat looks again counts as
    still tracking. If it matters, hold a SYNCHRONIZE handle per game slot:
    an ID can't be reused while one is open.
26. C files don't recompile when only a header they include changes (cabal
    compares the .c with its .o): touch the .c, or build clean, after
    editing a header.
27. Quitting takes 250 to 420 ms with `window = haskell`, against 90 ms with
    `window = c`: find where the time goes.
28. The binding lists' `quiet` and `swallowing` (`TrackKat.Gui.Bindings`)
    are `IORef Bool`s: give them types that say what each state means.
29. A calibration loaded from the file counts all its remembered turning as
    turning about up (`turnedAbout`), so the nods and tilts behind it are
    lost, and a wrong level is corrected 1.5 to 2 times more slowly than
    one learnt in the same session. Saving the whole scatter would keep
    them, at the cost of a change to the file.

## Promises that don't hold yet

Things the code looks as if it promises, or that would be good to promise,
that tests found false. None is fixed.

30. A frame is dropped if its stripe bytes happen to spell the next frame's
    header.
31. The mirror-image belief's least chance (`Belief.leastChance`) is applied
    before scaling, so strong evidence goes below it; `normalise` is not
    idempotent.
32. A saved level more than about 45° from the camera's reloads as a
    perpendicular one.
33. `verdict`'s accepted score and `score` sum in different orders and can
    differ in the last bit; a NaN score is accepted.
34. `rotationVector` loses turns below about 1e-7 rad; `rotateToward` does
    not turn toward the exactly opposite direction; `levelFromUp (V3 0 0 1)`
    is not a rotation.
35. Not every `Config` value survives render-then-parse: out-of-range
    steadiness, empty or sub-0.0001 Points, joystick names ending in "(n)".
36. `parseNumber` is not correctly rounded and accepts "--5"; `renderNumber`
    can write "-0".
37. A Points curve can turn back by one ulp at a knot.
38. `Belief.weighed` given a score that is impossible both ways, alike and
    unalike, gives no belief but not-a-numbers; nothing gives it one today,
    as how far a head is turned is never scored impossible.
39. `NoTrim` and a trim of zero disagree once the curved view passes half a
    turn.
40. `solvePose` promises reprojection, not pose: up to about 0.07° and
    0.16 mm off at under 1e-3 px.
41. `parseVersion "0.1" < parseVersion "0.1.0"`.
42. `matches` considers only the first 8 blobs, in the order given.
43. The most a way of making out the clip is reckoned to score, before it is
    solved, is right only to within a slack (`Tracker.Choose.boundSlack`):
    what the sizes say is reckoned at a few distances, not all.
44. One frame of the clip's three blobs, with nothing else known, is at
    some poses less than nine times likelier the clip than not, nearer than
    about 400 mm, and isn't taken until it is.
45. Before any size is learnt, a blob just where a reflector should be, a
    ninth the size of the other two or less, ranks below that reflector
    unseen and the blob a stray. `alikeness` counts a blob as all of its
    reflector by how likely that is of the blob alone (`readWhole`), which
    against a size known only to within six times is all but sure; so the
    small blob pays a gaussian's tail for being unlike the others, 7 nats at
    a tenth their size, where the three reckoned together make it a
    reflector showing in part, 5 nats at `partShowing`'s chance. What a
    small blob teaches (`learntFrom`) and how much its place counts
    (`sightWeight`, by the size expected before any is learnt) are reckoned
    of the blob alone likewise.
46. Two blobs are one reflector's pieces only inside a round disc of their
    pixels, and tape on a curved tab shows wider than tall: a piece at its
    end is left a stray. And what the second piece gains (`pieces`) is
    reckoned as for halves, the least it can be; a chip's centre has a
    quarter the room.
47. The clip followed onto a light beside a reflector gone dark keeps to
    the light for a few frames after the reflector shows again, until doubt
    outweighs the turn back.
48. A settings reload that changes nothing still rebinds hotkeys and
    re-shows settings.
49. Keys and buttons are only looked at when frames arrive, so they do nothing
    while the camera is away, and then every press made meanwhile acts at
    once when it is back, up to 64 presses and releases; and a hold begins,
    and a tap that waited on a double is made, only at a frame.
50. A key whose release Windows never tells of, as when the screen is locked
    while it is down, stays held, and aiming its hold began stays on, until
    the key is next pressed.
51. With two keys down that each aim while held, letting go of either ends
    aiming.
52. `describeChanges` says a list of bindings emptied as `trim = `, with a
    space after it.
53. Pause after a recenter with the clip out of sight holds the centered
    view, not the pose games last saw.
54. A "Check for updates" click with no network still puts off the next
    automatic look by four hours.
55. The trim log line can print "-0".
56. A failed write of the served-game file is never retried.
57. Camera diagnostics ("# …" lines) are developer lines but go to the
    window log.

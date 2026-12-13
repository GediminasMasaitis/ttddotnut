# ttddotnut

An AI for [OpenTTD](https://www.openttd.org/). It plans every route by its estimated return, builds
railways, road services, air routes and ship routes, and keeps reinvesting what they earn.

- OpenTTD 14 or newer (script API 14).
- No libraries needed.

## How it plays

1. **Survey.** Every producer of every cargo is ranked. For the promising ones the planner prices
   concrete services to nearby acceptors with each transport mode: which vehicle, how many, what the
   infrastructure costs, what it earns per year.
2. **One queue.** New lines, feeders into existing lines, deliveries of raw material to industries the
   company already hauls from, and onward transport of what those industries make all compete in a
   single queue, ranked by one figure: return on investment while money is short, income per day of
   construction once money is plentiful.
3. **Build best first**, pacing the spending so that lines already built can still get the vehicles
   they were planned with.
4. **Upkeep** about once a week: add vehicles where cargo waits, withdraw idle ones, replace engines,
   pause lines whose destination stopped accepting, remove lines that do not pay.

## Layout

| Folder | Contents |
|---|---|
| `kernel/` | logging, calendar, settings snapshot, money, command wrappers and the undo journal |
| `world/` | tile arithmetic, terrain, cargo catalogue, towns and industries as cargo nodes |
| `economy/` | the appraisal record and its arithmetic, the planner |
| `transport/` | the mode registry, what all lines share, shared fleet management |
| `rail/` `road/` `air/` `water/` | one transport mode each, registered through `transport/modes.nut` |
| `ops/` | the director: main loop and periodic upkeep |

Each transport mode is a plug-in with the same small interface (`quote`, `resize`, `suits`, `build`,
`restore`), described at the top of `transport/modes.nut`.

## Settings

Transport modes can be switched off one by one, the cargo can be limited to passengers and mail or
to freight, and the log detail can be chosen.

## Credits and licence

The playing style of ttddotnut follows [AAAHogEx](https://github.com/rei-artist/AAAHogEx) by
Rei Ishibashi: the way routes are appraised and compared, the single ranked queue with follow-up
plans, borrow-on-demand financing and the station and track conventions were studied from it. The
code of ttddotnut was written anew with its own structure.

Licensed under the GNU General Public License v3, like AAAHogEx; see `LICENSE`.

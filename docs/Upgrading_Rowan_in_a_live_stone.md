# Upgrading Rowan in a live stone

A proposal, not yet implemented. It is here for a decision.

## The problem

A stone keeps the Rowan its extent was built with. A project that needs a newer
Rowan, in the same GemStone version, has two choices today: make the stone
again from a newer extent, or reload Rowan itself.

Rowan ships two scripts that are near this and neither is it:

- `bin/updateRowan.stone` attaches Rowan to a product tree and reloads it. It
  knows Rowan 2.0.0 to 3.0.0 and stops there.
- `upgrade/bin/upgradeImageRowan.stone` repairs Rowan after `upgradeImage`, for
  a move between GemStone versions.

So each project wrote its own. Grail's `tests/upgrade/reload_rowan.gs`, which
others have copied, is the twenty lines that `tests/bin/rowanUnitTest.stone`
uses to load Rowan for its tests: take the loaded load specifications of Rowan
and RowanClientServices, point them at a directory, load. Nobody supports that
use, and nothing says what it promises.

What is known, from Grail's upgrade test and from a reload of a second stone
with committed application data (4.0.0.a10, `195677b5e` to `e638ab9a1`):

- The reload works and takes 2.3 s. The data reads back and the projects loaded
  before it load again.
- It needs every project directory to be a git repository. The product's
  `projects/RowanClientServicesV3` is not one, and the load stops on
  `git rev-parse` until the directory is copied and `git init`ed.
- A reload that changes the shape of a class leaves that class's stored
  instances on the old version. With one instance variable added to
  `RwLoadedSourceModule`, all 423 instances in three stored source registries
  stayed on the old class and did not understand the new accessor.

## The proposal

Four parts. Each is useful without the others.

### 1. A supported script

`bin/upgradeRowan.stone`, run as SystemUser:

```
upgradeRowan.stone --from=<directory> [--commit]
```

`<directory>` holds Rowan and RowanClientServices under the names the loaded
load specifications give them (`RowanV3`, `RowanClientServicesV3`). Each may be
a git checkout or a plain copy, such as the product's `projects` directory. A
plain copy is loaded as a read-only disk repository; its commit id comes from
`externals.sha.txt` beside it when there is one, and is otherwise recorded as
unknown.

The script audits the loaded projects, loads, audits again, and commits only
with `--commit` and only if the second audit is clean. Otherwise it aborts and
exits non-zero, and the stone is as it was.

### 2. A stated guarantee

After a successful upgrade, in the same GemStone version:

- Every project that was loaded is still loaded, and its audit is as clean as
  it was before.
- No object that is not Rowan's own has changed.
- Rowan's own persistent state (loaded projects, registered package formats,
  registered source registries) is still there and still reads.
- Instances of Rowan's Source Units classes that loaders have stored are on the
  current class versions (part 3).

Not promised: a downgrade, an upgrade across GemStone versions, or an upgrade
while other sessions are logged in.

### 3. Source registries are migrated

A loader stores instances of `RwSourceRegistry`, `RwLoadedSourceModule`,
`RwSourceModule`, `RwSourceSegment` and `RwSourceChange`. They are Rowan's
classes in somebody else's data. Rowan either migrates them or tells every
loader to make its registries again.

Proposed: Rowan migrates them. The upgrade script finds the Source Units
classes that got a new version and migrates their instances with
`RwGsInstanceMigrator`. To make that sufficient, a rule for those classes: new
state reads correctly when it is nil, so a migrated instance needs no fix-up.
The state added so far follows it (`properties`, a segment's `fingerprint` and
`hasText`).

A loader whose registry is derived from files may still rebuild it instead.

### 4. A loader can ask what Rowan it has

- `Rowan supports: aSymbol` answers whether this Rowan has a named feature:
  `#sourceUnits` for the package, and a name for each later round of API
  (`#sourceLoadSets` for artifacts, dependencies, generations and
  `recordLoads:expecting:`; `#sourceFingerprintSegments`). A loader checks
  before it uses one, and says what is missing.
- A project declares the Rowan it needs
  ([Rowan#977](https://github.com/GemTalk/Rowan/issues/977)), as a version
  range or a list of those features, checked when its specification is read.

## Open questions

1. **Rowan's own instances.** Part 3 covers the Source Units classes. What
   happens to stored instances of Rowan's other classes (loaded projects,
   loaded packages) when a reload changes their shape? The platform's instance
   migrator defaults to no migration. Either the same migration applies to all
   of Rowan's classes, or the guarantee names the classes whose shape may not
   change within a GemStone version.
2. **Other sessions.** A session logged in during the upgrade keeps methods of
   the old Rowan until it aborts. Is the rule "no other sessions", checked by
   the script, or is a rolling upgrade wanted?
3. **Features or versions.** `Rowan version` has been 3.6.0 for every commit of
   `masterV4` so far, so it cannot tell two of them apart. Feature names can.
   Should the version move with each API round instead, and `supports:` not
   exist?
4. **The commit id of a plain directory.** Rowan records a loaded project's
   commit, and a loader may check it when it builds a stone. What should it be
   when the source is not a repository and there is no `externals.sha.txt`?
5. **The projects Rowan requires.** Cypress and STON load with Rowan from the
   same directory. FileSystemGs, Announcements and the others in the product's
   `projects` do not. Should the script reload those too when the directory has
   them?
6. **A test.** The guarantee needs one in Rowan's own suite: a stone from the
   last released extent, with a loaded sample project and a stored source
   registry, upgraded to the branch under test. It commits and needs its own
   stone, which no test in `Rowan-Tests` does today.

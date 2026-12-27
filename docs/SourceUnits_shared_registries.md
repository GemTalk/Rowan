# A directory of source registries

A proposal, not yet implemented. It is here for a decision.

## The problem

A loader for another language records what it loaded in an
`RwSourceRegistry`. The registry is the loader's own object, kept where the
loader keeps its other state: Grail has one for each namespace, and another
loader might keep one for each application.

Nothing leads from Rowan to those registries. A tool that wants to show "the
loaded Python project", its modules and which of them were edited in the
image, has to know each loader and where it hides its registry. Jadeite cannot.
A user whose symbol list lacks `RowanTools` cannot even name the class; it
reaches one only through `Rowan sourceUnits`.

Smalltalk projects do not have this problem: `Rowan projectNames` answers every
loaded project.

## The proposal

Rowan keeps a directory: a name for each registry a loader chose to make
public. A loader registers its registry when it creates it and unregisters it
when the application is removed. A tool asks Rowan for the directory.

The directory is persistent, like the registry of package formats
(`RwPackageFormat register:`): whoever registers commits.

Registering is optional. A registry that is not registered works as it does
today.

## The smallest API

On `RwSourceUnits`, which loaders and tools reach as `Rowan sourceUnits`:

| Message | Answers |
| --- | --- |
| `register: aRegistry named: aString` | Makes `aRegistry` known under `aString`. An error if another registry has the name. |
| `unregister: aString` | Forgets the name. Nothing if it is not known. |
| `registries` | A new dictionary from each name to its registry. |
| `registryNamed: aString ifAbsent: aBlock` | One registry. |

A name is any string. The suggested form is the format's name, a colon, and
what the loader calls the application: `python:brainfreeze`, `python:billing`.

Nothing else changes. `RwSourceRegistry` does not learn its own name.

## Where the directory lives

A class variable of `RwSourceUnits`, holding a dictionary, as
`RwPackageFormat` holds `RegisteredFormats`. A session reads it through the
class, so it needs no new global and no symbol-list change.

## Open questions

1. **Who may register.** The class variable is in SystemUser's security
   policy. A loader that runs as an ordinary user could not write the
   dictionary. Three ways out:
   - registration is an install step, run as SystemUser or DataCurator;
   - the dictionary is put in a policy that the loaders' users may write;
   - each user has its own directory in `UserGlobals`, and `registries`
     gathers those the session can read.

   The first is the least machinery and matches how a package format is
   registered. It rules out an application created at run time by an ordinary
   user.
2. **Reading a registered registry.** The directory can answer a registry the
   tool's user may not read, because it lives in the loader's policy. Should
   `registries` leave those out, or answer them and let the read fail?
3. **Two sessions registering at once.** With a plain dictionary one of them
   gets a commit conflict and tries again. A reduced-conflict dictionary avoids
   that, at the cost of a silent overwrite when both use one name. Registering
   is rare, so the plain dictionary seems right.
4. **Lifetime.** The directory keeps a registry alive. A loader that drops an
   application without unregistering leaks the registry and all its text.
   Should `registries` drop entries that have no loaded modules, or is that the
   loader's business?
5. **What a tool can do with one.** A registry answers what is loaded and what
   is dirty. It cannot load a module again or write an edit back to its file:
   only the loader can. If Jadeite is to offer those, the directory entry needs
   the loader as well, and the loader a small protocol (`reload:`, `write:`).
   That is a larger design and is not proposed here.
6. **A Rowan upgrade.** The directory must survive a reload of Rowan
   ([Upgrading Rowan in a live stone](Upgrading_Rowan_in_a_live_stone.md)).
   A class variable does, as long as the reload keeps the values of a class it
   makes a new version of. That needs a test before this is relied on.

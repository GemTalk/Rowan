"
Rowan projectTools dependencies: manages the #dependencies of a top-level project, given by its root directory (the directory holding rowan/project.ston, or project.ston), and its lock file, rowan/resolved.ston beside its project.ston. The rowan command is a thin layer over it.

- add:requirement:in: adds an entry to the #dependencies of project.ston, resolves, and writes the lock file.
- resolveIn: resolves what the lock file does not satisfy yet, and writes it, without loading.
- update:in: resolves again, letting the dependencies named (all of them when nil) move to the newest versions their requirements allow, and rewrites the lock file.
- outdatedIn: lists the dependencies with newer versions, within their requirements and overall (pre-releases only where a requirement opts into them). It changes nothing, and needs the lock file.
- loadIn: loads the project and its dependencies, as the lock file pins them, into this stone.

All but outdatedIn: answer what they changed, for display: an Array of { identity. before. after }, sorted by identity, where before and after describe a pin (its version, else its commit or local path), and are nil where there was none. For loadIn:, that is the dependencies loaded.

The dependency source is asked for with RwDependencySourceNotification, as a load asks for it (see RwDependencyLoad): handle it to use another source or cache.
"
Class {
	#name : 'RwPrjDependenciesTool',
	#superclass : 'RwProjectTool',
	#category : 'Rowan-Tools-Core'
}

{ #category : 'smalltalk api' }
RwPrjDependenciesTool >> add: aUrlOrNil requirement: aDictionary in: projectRoot [
	"Add to the #dependencies of the project in projectRoot a dependency on aUrlOrNil (nil for a #localPath in aDictionary), picked as aDictionary says (#from, #upToNextMinor, #exact, #range, #branch, #commit or #localPath, and optionally #loadSpec); then resolve, and write the lock file. Answer what changed in the lock file. If the add fails, project.ston and the lock file are left as they were, and the error is passed on."

	| file original specification spec |
	file := self projectSpecFileIn: projectRoot.
	original := file contents.
	specification := RwSpecification fromFile: file pathString.
	spec := Dictionary new.
	aDictionary keysAndValuesDo: [ :key :value | spec at: key put: value ].
	aUrlOrNil ifNotNil: [ :url | spec at: #url put: url ].
	specification dependencies: specification dependencies asArray , {(RwProjectDependency fromSpec: spec)}.
	file
		writeStreamDo: [ :fileStream |
			fileStream truncate.
			STON put: specification copy initializeForExport onStreamPretty: fileStream ].
	^ [ self resolveIn: projectRoot ]
		on: Error
		do: [ :ex | 
			"the lock file is written only once the resolve has succeeded"
			file
				writeStreamDo: [ :fileStream | 
					fileStream
						truncate;
						nextPutAll: original ].
			ex pass ]

]

{ #category : 'private' }
RwPrjDependenciesTool >> changesFrom: before to: after [
	"The pins that differ between before and after (RwResolvedDependencies), as { identity. before. after }, sorted by identity"

	| identities changes |
	identities := Dictionary new.
	before pins do: [ :pin | identities at: pin identity asLowercase put: pin identity ].
	after pins do: [ :pin | identities at: pin identity asLowercase put: pin identity ].
	changes := OrderedCollection new.
	identities keys asSortedCollection
		do: [ :key |
			| old new |
			old := (before pinFor: key) ifNotNil: [ :pin | self describePin: pin ].
			new := (after pinFor: key) ifNotNil: [ :pin | self describePin: pin ].
			old = new
				ifFalse: [
					changes
						add:
							{(identities at: key).
							old.
							new} ] ].
	^ changes asArray

]

{ #category : 'private' }
RwPrjDependenciesTool >> dependencyLoadIn: projectRoot [
	"The dependency load of the project in projectRoot, which has resolved its dependencies if the lock file does not satisfy them, but not written the lock file"

	^ RwDependencyLoad forProject: (RwDependencyLoadSpecBuilder new loadSpecForProjectIn: projectRoot) resolveProject

]

{ #category : 'private' }
RwPrjDependenciesTool >> describePin: aPin [

	^ aPin version
		ifNil: [
			aPin isLocal
				ifTrue: [ aPin localPath ]
				ifFalse: [ aPin commit ] ]

]

{ #category : 'private' }
RwPrjDependenciesTool >> loadedDependencyPins [
	"The pins the dependencies loaded in the image were loaded at"

	| pins |
	pins := RwResolvedDependencies new.
	Rowan image loadedProjects
		do: [ :loadedProject | loadedProject dependencyPinSpec ifNotNil: [ :pinSpec | pins addPin: (RwDependencyPin fromSpec: pinSpec) ] ].
	^ pins

]

{ #category : 'smalltalk api' }
RwPrjDependenciesTool >> loadIn: projectRoot [
	"Load the project in projectRoot and its dependencies, as its lock file pins them (resolving and writing the lock file first if it does not satisfy the dependencies). Answer what changed in the dependencies loaded."

	| before |
	before := self loadedDependencyPins.
	(RwDependencyLoadSpecBuilder new loadSpecForProjectIn: projectRoot) resolveProject load.
	^ self changesFrom: before to: self loadedDependencyPins

]

{ #category : 'private' }
RwPrjDependenciesTool >> newestVersionFor: aPin in: aResolvedProject source: anRwDependencySource [
	"The newest version of the dependency aPin pins, printed, or nil if it has none. Pre-releases are opt-in: one counts only if the requirement of aResolvedProject (the top-level project) on the dependency opts into pre-releases of its version, or aPin is a pre-release of that version."

	| requirement pinned versions |
	requirement := (aResolvedProject dependencies
		detect: [ :each | each identity asLowercase = aPin identity asLowercase ]
		ifNone: [ nil ]) ifNotNil: [ :dependency | dependency requirement ].
	pinned := aPin version asRwSemanticVersionNumber.
	versions := ((anRwDependencySource versionsFor: (self versionsDependencyFor: aPin)) collect: [ :pair | pair first ])
		select: [ :version | 
			version preReleaseVersion isEmpty
				or: [ 
					(pinned preReleaseVersion notEmpty and: [ version normalVersion = pinned normalVersion ])
						or: [ requirement notNil and: [ requirement preReleaseOptIns includes: version normalVersion ] ] ] ].
	^ versions isEmpty
		ifTrue: [ nil ]
		ifFalse: [ versions last printString ]

]

{ #category : 'smalltalk api' }
RwPrjDependenciesTool >> outdatedIn: projectRoot [
	"Answer the dependencies the lock file of the project in projectRoot pins at a version older than the newest their requirements allow, or than the newest overall (see newestVersionFor:in:source:), as an Array of { identity. pinned. newestAllowed. newestOverall } sorted by identity. Signal an Error if there is no lock file, unless there is nothing to lock (no dependencies, or only on projects the GemStone product ships), when nothing is outdated. Neither the lock file nor project.ston is written."

	| project load locked newest outdated |
	project := (RwDependencyLoadSpecBuilder new loadSpecForProjectIn: projectRoot) resolveProject.
	(RwDependencyLoad lockFileOf: project) exists
		ifFalse: [
			(RwDependencyLoad dependenciesToLockOf: project) isEmpty
				ifTrue: [ ^ #() ].
			^ self error: project projectName printString , ' has no rowan/resolved.ston; run rowan resolve first' ].
	load := RwDependencyLoad forProject: project.
	locked := RwResolvedDependencies readFrom: load lockFile.
	load update: nil.
	newest := load pins.
	outdated := OrderedCollection new.
	locked pins
		do: [ :pin |
			pin version
				ifNotNil: [ :pinned |
					| allowed overall |
					allowed := (newest pinFor: pin identity) ifNotNil: [ :each | each version ].
					overall := self newestVersionFor: pin in: project source: load source.
					(allowed = pinned and: [ overall = pinned ])
						ifFalse: [
							outdated
								add:
									{(pin identity).
									pinned.
									allowed.
									overall} ] ] ].
	^ outdated asArray

]

{ #category : 'private' }
RwPrjDependenciesTool >> projectSpecFileIn: projectRoot [
	"rowan/project.ston, else project.ston, in projectRoot"

	| root |
	root := projectRoot asFileReference.
	^ (#('rowan/project.ston' 'project.ston') collect: [ :each | root resolveString: each ])
		detect: [ :each | each exists ]
		ifNone: [ self error: 'There is no rowan/project.ston or project.ston in ' , root pathString ]

]

{ #category : 'smalltalk api' }
RwPrjDependenciesTool >> resolveIn: projectRoot [
	"Resolve the dependencies of the project in projectRoot that its lock file does not satisfy, and write the lock file, without loading. Answer what changed in the lock file."

	| load before |
	load := self dependencyLoadIn: projectRoot.
	before := RwResolvedDependencies readFrom: load lockFile.
	load writeLockFile.
	^ self changesFrom: before to: load pins

]

{ #category : 'smalltalk api' }
RwPrjDependenciesTool >> update: identitiesOrNil in: projectRoot [
	"Resolve the dependencies of the project in projectRoot again, letting those identitiesOrNil names (all of them when nil) move to the newest versions their requirements allow, and rewrite the lock file. Signal an Error for an identity that is neither a dependency nor in the lock file. Answer what changed in the lock file."

	| load before |
	load := self dependencyLoadIn: projectRoot.
	before := RwResolvedDependencies readFrom: load lockFile.
	load
		update: identitiesOrNil;
		writeLockFile.
	^ self changesFrom: before to: load pins

]

{ #category : 'private' }
RwPrjDependenciesTool >> versionsDependencyFor: aPin [
	"A dependency on aPin's url, to ask the source for its versions"

	^ RwProjectDependency
		fromSpec:
			(Dictionary new
				at: #url put: aPin url;
				at: #commit put: aPin commit;
				yourself)

]

"
The dependencies of one load of a top-level project: the pins they are loaded at, and the load specs that load them.

The pins come from the top-level project's lock file, rowan/resolved.ston beside its project.ston. When there is none, or it no longer satisfies the project's #dependencies, the dependencies are resolved first, and the lock file is written (writeLockFile) once the project set has been read and checked, as bundle install does. update: resolves them again from the lock file, letting those it names move to the newest versions allowed, for writeLockFile to write, as bundle update does. Only the top-level project's lock file counts: a dependency's own dependencies are loaded at the pins the top-level lock file has for them.

A stone holds one version of each dependency. A dependency already loaded (as a dependency) at the pinned commit is used as it is, and so is one at another version that the new load allows when another loaded top-level project requires it; that is reported (RwDependencyKeptAtLoadedVersionNotification). When another loaded top-level project requires it and the new load does not allow the version it is loaded at, the load is refused (RwDependencyConflict) before the image changes, naming both projects, both requirements and the loaded version.

A project loaded outside dependency management (shipped with the GemStone product, as Rowan is, or loaded by hand) is fixed: when a dependency on it is to be loaded, its pin is not loaded, the dependency is checked against the version loaded, and the project is never replaced, nor written to (it may belong to another user). The lock file does not depend on what is loaded in the image: a dependency on a project loaded by hand is resolved and pinned like any other, and its pin is kept. Only a dependency on a project the GemStone product ships, which every image has, is checked when resolving instead, and is never fetched or pinned. Such a project has no dependencyPinSpec, was not loaded from a checkout the dependency source made, and has the name of the dependency's identity, or, once the dependency's load spec is known, of its project. Only Rowan is refused as the GemStone product having the wrong version.

Each pinned commit is checked out by the dependency source (asked for once per load with RwDependencySourceNotification), into its cache, and RwDependencyLoadSpecBuilder makes the load spec that loads the dependency from that checkout. A pinned version whose tag now names another commit is refused.

One project reached both through #projectNames (the old way, a load spec in rowan/projects) and through #dependencies within one load is an error: noteProjectNamesRoute: is told of each project reached the old way.

The load is attached (attachTo:) to the project set it reads, and once that project set has changed the image, recordLoad records in the loaded project of each dependency that the top-level project requires it (RwLoadedProject>>requiredBy) and the pin it was loaded at.
"
Class {
	#name : 'RwDependencyLoad',
	#superclass : 'Object',
	#instVars : [
		'project',
		'source',
		'pins',
		'builder',
		'checkouts',
		'projectNamesRoute',
		'dependencyRoute',
		'lockFileIsStale',
		'handled',
		'loadedDependencies',
		'fixedProjects'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'loading' }
RwDependencyLoad class >> checkTopLevelLoadOf: aProjectName [
	"Signal an Error if the project named aProjectName was loaded as a dependency: it stays at the pin the lock files of the projects that require it give it, so it is not loaded as a top-level project, which would use its own lock file"

	| loadedProject requirers text |
	loadedProject := Rowan image loadedProjectNamed: aProjectName ifAbsent: [ ^ self ].
	loadedProject dependencyPinSpec ifNil: [ ^ self ].
	requirers := loadedProject requiredBy asSortedCollection asArray.
	text := WriteStream on: String new.
	text nextPutAll: 'Cannot load ' , loadedProject name printString , ' as a top-level project: it was loaded as a dependency'.
	requirers isEmpty
		ifTrue: [
			text nextPutAll: ', and no loaded project requires it now. Unload it, then load it'.
			^ self error: text contents ].
	text nextPutAll: ' of '.
	requirers do: [ :each | text nextPutAll: each printString ] separatedBy: [ text nextPutAll: ', ' ].
	text nextPutAll: '. Reload '.
	requirers do: [ :each | text nextPutAll: each printString ] separatedBy: [ text nextPutAll: ', ' ].
	text nextPutAll: ' instead'.
	^ self error: text contents

]

{ #category : 'loading' }
RwDependencyLoad class >> checkTopLevelLoadsIn: aProjectSetDefinition [
	"Signal an Error (see checkTopLevelLoadOf:) if aProjectSetDefinition, about to be loaded, was read for a top-level project (noteTopLevelProjectNamed:in:) that was loaded as a dependency. Only the projects the load was asked for are checked: those reached from them, through #dependencies or #projectNames, load as they did before, and so does a project set not read for a top-level project (a loaded project's definition, changed in the image)."

	(aProjectSetDefinition _attributes at: #'topLevelProjectNames' ifAbsent: [ #() ])
		do: [ :projectName | self checkTopLevelLoadOf: projectName ]

]

{ #category : 'accessing' }
RwDependencyLoad class >> dependenciesToLockOf: aResolvedProject [
	"The dependencies of aResolvedProject, the top-level project, that its lock file pins (see topLevelDependencies). Nothing is resolved or fetched: when there are none, there is no lock file to write."

	^ self basicNew
		setUnresolvedProject: aResolvedProject source: (self sourceFor: aResolvedProject);
		topLevelDependencies

]

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject [
	"Answer the dependency load of aResolvedProject, the top-level project, with the source that RwDependencySourceNotification answers, or its default source if a handler answers nil"

	^ self forProject: aResolvedProject source: (self sourceFor: aResolvedProject)

]

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject source: anRwDependencySource [
	"Answer the dependency load of aResolvedProject, the top-level project, resolving its dependencies first if the lock file does not satisfy them (see writeLockFile)"

	^ self basicNew
		setProject: aResolvedProject source: anRwDependencySource;
		yourself

]

{ #category : 'accessing' }
RwDependencyLoad class >> lockFileOf: aResolvedProject [
	"rowan/resolved.ston, beside the project.ston of aResolvedProject, a top-level project"

	^ (aResolvedProject repositoryRoot resolveString: aResolvedProject projectSpecFile) parent / 'resolved.ston'

]

{ #category : 'loading' }
RwDependencyLoad class >> noteTopLevelProjectNamed: aProjectName in: aProjectSetDefinition [
	"aProjectSetDefinition was read for the top-level project named aProjectName: if it is loaded, checkTopLevelLoadsIn: refuses it when that project was loaded as a dependency. Reading it is not refused. Answer aProjectSetDefinition."

	(aProjectSetDefinition _attributes at: #'topLevelProjectNames' ifAbsentPut: [ Set new ]) add: aProjectName.
	^ aProjectSetDefinition

]

{ #category : 'loading' }
RwDependencyLoad class >> recordLoadOf: aProjectSetDefinition [
	"aProjectSetDefinition has changed the image: record what the dependency loads attached to it loaded. A project in it that declares no #dependencies requires nothing any more: report the loaded projects it required before."

	| loads topLevelNames withoutDependencies loadedProjects |
	loads := aProjectSetDefinition _attributes at: #'dependencyLoads' ifAbsent: [ #() ].
	loads do: [ :each | each recordLoad ].
	topLevelNames := (loads collect: [ :each | each project projectName ]) asSet.
	withoutDependencies := aProjectSetDefinition definitions values
		select: [ :each | each dependencies isEmpty and: [ (topLevelNames includes: each projectName) not ] ].
	withoutDependencies isEmpty
		ifTrue: [ ^ self ].
	loadedProjects := Rowan image loadedProjects.
	withoutDependencies
		do: [ :each | self reportNoLongerRequiredBy: each projectName except: #() in: loadedProjects ]

]

{ #category : 'private' }
RwDependencyLoad class >> reportNoLongerRequiredBy: aProjectName except: projectNames in: loadedProjects [
	"The top-level project aProjectName has just loaded, and requires none of loadedProjects but those named projectNames: the others it required before no longer list it in their requiredBy, stay loaded, and are reported"

	((loadedProjects
		select: [ :each | 
			each dependencyPinSpec notNil
				and: [ (each requirementOf: aProjectName) notNil and: [ (projectNames includes: each name) not ] ] ])
		asSortedCollection: [ :a :b | a name <= b name ])
		do: [ :loadedProject | 
			loadedProject removeRequiredBy: aProjectName.
			RwDependencyNoLongerRequiredNotification signalFor: loadedProject name requiredBy: aProjectName ]

]

{ #category : 'private' }
RwDependencyLoad class >> sourceFor: aResolvedProject [
	"The source that RwDependencySourceNotification answers for aResolvedProject, the top-level project, or its default source if a handler answers nil"

	| notification |
	notification := RwDependencySourceNotification new
		projectRoot: aResolvedProject repositoryRoot;
		yourself.
	^ notification signal ifNil: [ notification defaultAction ]

]

{ #category : 'private' }
RwDependencyLoad >> addLoadSpecFor: pin reference: reference dependency: dependency declaredBy: aResolvedProject to: loadSpecs byIdentity: byIdentity [
	"Add to loadSpecs the load spec that loads what reference names of the dependency pinned by pin, or add its components to the load spec already made for it. A project loaded outside dependency management whose name differs from the dependency's identity is recognized here, once the load spec names it: it is checked, not loaded over."

	| key loadSpec |
	key := pin identity asLowercase.
	loadSpec := builder
		loadSpecFor: pin
		reference: reference
		checkout: (self checkoutFor: pin)
		loadSpecName: (dependency ifNotNil: [ :each | each loadSpecName ]).
	(self fixedProjectNamed: loadSpec projectName)
		ifNotNil: [ :loadedProject | 
			self checkFixedProject: loadedProject for: dependency declaredBy: aResolvedProject projectName.
			^ self ].
	(byIdentity at: key ifAbsent: [ nil ])
		ifNil: [ 
			self noteDependency: pin identity projectName: loadSpec projectName.
			handled
				at: key
				ifAbsentPut: [ 
					{(loadSpec projectName).
					(pin asSpec).
					(self describe: dependency declaredBy: aResolvedProject projectName)} ].
			byIdentity at: key put: loadSpec.
			loadSpecs add: loadSpec ]
		ifNotNil: [ :existing | existing addComponentNames: loadSpec componentNames ]

]

{ #category : 'loading' }
RwDependencyLoad >> attachTo: aProjectSetDefinition [
	"Attach the receiver to aProjectSetDefinition, read for it, so that its load is recorded (recordLoad) once the project set has changed the image. Answer aProjectSetDefinition."

	(aProjectSetDefinition _attributes at: #'dependencyLoads' ifAbsentPut: [ OrderedCollection new ]) add: self.
	^ aProjectSetDefinition

]

{ #category : 'private' }
RwDependencyLoad >> checkFixed: aDependency declaredBy: aProjectNameOrNil [
	"Answer the loaded project aDependency is on if it was loaded outside dependency management (shipped with the GemStone product, or loaded by hand), else nil. Such a project is fixed: signal an RwDependencyConflict if aDependency (declared by the project named aProjectNameOrNil, the top-level project when nil) does not allow the version loaded."

	^ (self fixedProjectFor: aDependency)
		ifNotNil: [ :loadedProject | 
			"nothing is recorded in it: it may belong to another user (Rowan belongs to SystemUser)"
			self
				checkFixedProject: loadedProject
				for: aDependency
				declaredBy: (aProjectNameOrNil ifNil: [ project projectName ]) ]

]

{ #category : 'private' }
RwDependencyLoad >> checkFixedProject: loadedProject for: aDependency declaredBy: aProjectName [
	"loadedProject was loaded outside dependency management and is never fetched or replaced: answer it if aDependency (declared by the project named aProjectName) allows the version loaded, else signal an RwDependencyConflict that says what to do"

	| version explanation |
	version := self versionOfFixedProject: loadedProject.
	(aDependency requirement notNil and: [ version notNil and: [ aDependency requirement allows: version ] ])
		ifTrue: [ ^ loadedProject ].
	explanation := 'Cannot load ' , project projectName printString , ': '
		, (self describe: aDependency declaredBy: aProjectName) , ', but '
		,
			((self isProductProject: loadedProject)
				ifTrue: [ 
					'the GemStone product has the wrong version of ' , loadedProject name printString , ': it has '
						, version printString
						, '. A project the product ships is checked against the version loaded, and never fetched or replaced' ]
				ifFalse: [ 
					loadedProject name printString
						,
							' is already loaded outside dependency management (shipped with the product, or loaded by hand), at version '
						,
							(version
								ifNil: [ 'unknown' ]
								ifNotNil: [ :each | each printString ])
						, '. Rowan does not replace it: unload ' , loadedProject name printString
						, ', or load it as a dependency, then load again' ]).
	^ RwDependencyConflict new
		explanation: explanation;
		signal: explanation

]

{ #category : 'private' }
RwDependencyLoad >> checkoutFor: aPin [
	"The checkout of aPin's commit (or, for a local pin, its directory), made once per load"

	^ checkouts
		at: aPin identity asLowercase
		ifAbsentPut: [ 
			| dependency |
			dependency := self dependencyForPin: aPin.
			self checkTagOf: aPin in: dependency.
			source checkoutFor: dependency commit: aPin commit ]

]

{ #category : 'private' }
RwDependencyLoad >> checkProduct: aDependency declaredBy: aProjectNameOrNil [
	"Answer the loaded project aDependency is on if it is a project the GemStone product ships, else nil. Signal an RwDependencyConflict if aDependency (declared by the project named aProjectNameOrNil, the top-level project when nil) does not allow the version loaded."

	^ (self fixedProjectFor: aDependency)
		ifNotNil: [ :loadedProject |
			(self isProductProject: loadedProject)
				ifTrue: [ self checkFixed: aDependency declaredBy: aProjectNameOrNil ]
				ifFalse: [ nil ] ]

]

{ #category : 'private' }
RwDependencyLoad >> checkTagOf: aPin in: aDependency [
	"Refuse a pinned version whose tag now names another commit than the pinned one: a published version was moved, and loading either commit silently would be wrong"

	| version |
	aPin version ifNil: [ ^ self ].
	version := aPin version asRwSemanticVersionNumber.
	(source versionsFor: aDependency)
		do: [ :pair | 
			(pair first = version and: [ pair last ~= aPin commit ])
				ifTrue: [ 
					^ self
						error:
							'The lock file ' , self lockFile pathString , ' pins version ' , aPin version , ' of the dependency '
								, aPin identity printString , ' at commit ' , aPin commit , ', but the tag for ' , aPin version
								, ' now names commit ' , pair last
								, '. A published version was moved: check the dependency, then update it to resolve it again' ] ]

]

{ #category : 'private' }
RwDependencyLoad >> dependencyForPin: aPin [
	"A dependency on exactly what aPin pins, to ask the source about"

	| spec |
	spec := Dictionary new.
	aPin isLocal
		ifTrue: [ spec at: #localPath put: aPin localPath ]
		ifFalse: [ 
			spec
				at: #url put: aPin url;
				at: #commit put: aPin commit ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwDependencyLoad >> describe: aDependency declaredBy: aProjectName [
	"What the project named aProjectName (the top-level project or a dependency) requires of aDependency, in words"

	| what |
	what := aDependency requirement
		ifNotNil: [ :requirement | requirement printString ]
		ifNil: [ 
			aDependency branch
				ifNotNil: [ :branch | 'branch ' , branch printString ]
				ifNil: [ 
					aDependency commit
						ifNotNil: [ :commit | 'commit ' , commit printString ]
						ifNil: [ 'the local checkout ' , aDependency localPath printString ] ] ].
	^ aProjectName printString , ' needs ' , what , ' of ' , aDependency identity printString

]

{ #category : 'private' }
RwDependencyLoad >> describePin: aPin [
	"The version a loaded dependency is at, in words"

	aPin isLocal
		ifTrue: [ ^ 'the local checkout ' , aPin localPath printString ].
	^ aPin version
		ifNil: [ 'commit ' , aPin commit ]
		ifNotNil: [ :version | version , ' (commit ' , aPin commit , ')' ]

]

{ #category : 'private' }
RwDependencyLoad >> fixedProjectFor: aDependency [
	"The loaded project, loaded outside dependency management, whose name is aDependency's identity, or nil"

	^ self fixedProjectNamed: aDependency identity

]

{ #category : 'private' }
RwDependencyLoad >> fixedProjectNamed: aProjectName [
	"The loaded project named aProjectName (compared without regard to case) if it was loaded outside dependency management, or nil"

	| loadedProject |
	loadedProject := self fixedProjects at: aProjectName asLowercase ifAbsent: [ ^ nil ].
	^ (source holdsCheckout: loadedProject repositoryRoot)
		ifTrue: [ 
			"loaded as a dependency, before dependencies were recorded"
			nil ]
		ifFalse: [ loadedProject ]

]

{ #category : 'private' }
RwDependencyLoad >> fixedProjects [
	"The loaded projects that were not loaded as dependencies, by name (lowercase), as they were before this load"

	fixedProjects
		ifNil: [ 
			fixedProjects := Dictionary new.
			Rowan image loadedProjects
				do: [ :loadedProject | 
					loadedProject dependencyPinSpec
						ifNil: [ fixedProjects at: loadedProject name asLowercase put: loadedProject ] ] ].
	^ fixedProjects

]

{ #category : 'testing' }
RwDependencyLoad >> includesDependencyNamed: aProjectName [
	"True when aProjectName is the project name or identity of a dependency this load has made a load spec for"

	^ dependencyRoute includesKey: aProjectName asLowercase

]

{ #category : 'testing' }
RwDependencyLoad >> isProductProject: aLoadedProject [
	"True for a project that really came with the GemStone product: Rowan itself"

	^ aLoadedProject name = 'Rowan'

]

{ #category : 'private' }
RwDependencyLoad >> loadedDependencies [
	"The loaded projects that were loaded as dependencies, by identity (lowercase), as they were before this load"

	^ loadedDependencies ifNil: [ loadedDependencies := self loadedDependenciesIn: Rowan image loadedProjects ]

]

{ #category : 'private' }
RwDependencyLoad >> loadedDependenciesIn: loadedProjects [
	"Those of loadedProjects that were loaded as dependencies, by identity (lowercase)"

	| result |
	result := Dictionary new.
	loadedProjects
		do: [ :loadedProject | 
			loadedProject dependencyPinSpec
				ifNotNil: [ :pinSpec | result at: (RwDependencyPin fromSpec: pinSpec) identity asLowercase put: loadedProject ] ].
	^ result

]

{ #category : 'private' }
RwDependencyLoad >> loadedProjectToUseFor: aPin dependency: aDependency declaredBy: aResolvedProject [
	"Answer the loaded project of the dependency aPin pins if it is to be used as it is, or nil to load aPin. A dependency is used as it is when it is loaded at aPin's commit, or when another loaded top-level project requires it and aDependency (declared by aResolvedProject) allows the version it is loaded at. Signal an RwDependencyConflict when another loaded top-level project requires it and aDependency does not allow that version: Rowan never changes a dependency under another application."

	| loadedProject loadedPin others explanation |
	loadedProject := self loadedDependencies at: aPin identity asLowercase ifAbsent: [ ^ nil ].
	loadedPin := RwDependencyPin fromSpec: loadedProject dependencyPinSpec.
	(aPin isLocal not and: [ loadedPin isLocal not and: [ loadedPin url = aPin url and: [ loadedPin commit = aPin commit ] ] ])
		ifTrue: [ ^ loadedProject ].
	others := (loadedProject requiredBy reject: [ :each | each = project projectName ]) asSortedCollection.
	others isEmpty
		ifTrue: [ ^ nil ].
	(aDependency notNil and: [ loadedPin satisfies: aDependency ])
		ifTrue: [ 
			self reportKept: loadedProject at: loadedPin insteadOf: aPin requiredBy: others.
			^ loadedProject ].
	explanation := WriteStream on: String new.
	explanation
		nextPutAll: 'Cannot load ' , project projectName printString , ': ';
		nextPutAll: (self describe: aDependency declaredBy: aResolvedProject projectName);
		nextPutAll: ', but ' , loadedProject name printString , ' is loaded at ';
		nextPutAll: (self describePin: loadedPin);
		nextPutAll: ' and required by '.
	others
		do: [ :each | 
			explanation
				nextPutAll: each printString;
				nextPutAll: ' ('.
			explanation
				nextPutAll: ((loadedProject requirementOf: each) ifNil: [ 'its requirement was not recorded' ]);
				nextPutAll: ')' ]
		separatedBy: [ explanation nextPutAll: ', ' ].
	explanation
		nextPutAll:
			'. Rowan does not change a dependency under another application: update that application''s lock file and load it again, or load into another stone'.
	^ RwDependencyConflict new
		explanation: explanation contents;
		signal: explanation contents

]

{ #category : 'loading' }
RwDependencyLoad >> loadSpecsFor: references declaredBy: aResolvedProject [
	"Answer the load specs, one per dependency, that load what references (RwComponentDependencyReferences used by the components of aResolvedProject, the top-level project or a dependency) name, at the pins of the lock file. References to one dependency are loaded by one load spec, with the components of each. A dependency on a project the product ships, or one used as it is, has none."

	| loadSpecs byIdentity |
	loadSpecs := OrderedCollection new.
	byIdentity := Dictionary new.
	references
		do: [ :reference | 
			| dependency |
			dependency := aResolvedProject dependencies
				detect: [ :each | each identity asLowercase = reference identity asLowercase ]
				ifNone: [ nil ].
			(dependency notNil and: [ (self checkFixed: dependency declaredBy: aResolvedProject projectName) notNil ])
				ifFalse: [ 
					self
						useOrLoad: reference
						dependency: dependency
						declaredBy: aResolvedProject
						into: loadSpecs
						byIdentity: byIdentity ] ].
	^ loadSpecs asArray

]

{ #category : 'accessing' }
RwDependencyLoad >> lockFile [
	"rowan/resolved.ston, beside the top-level project's project.ston"

	^ self class lockFileOf: project

]

{ #category : 'private' }
RwDependencyLoad >> noteDependency: identity projectName: projectName [

	dependencyRoute at: identity asLowercase put: identity.
	dependencyRoute at: projectName asLowercase put: identity.
	{identity.
	projectName}
		do: [ :name | 
			(projectNamesRoute includes: name asLowercase)
				ifTrue: [ self signalBothRoutesTo: projectName identity: identity ] ]

]

{ #category : 'loading' }
RwDependencyLoad >> noteProjectNamesRoute: aProjectName [
	"aProjectName is reached through #projectNames in this load; signal an Error if it is also reached through #dependencies"

	projectNamesRoute add: aProjectName asLowercase.
	(dependencyRoute at: aProjectName asLowercase ifAbsent: [ nil ])
		ifNotNil: [ :identity | self signalBothRoutesTo: aProjectName identity: identity ]

]

{ #category : 'accessing' }
RwDependencyLoad >> pins [
	"The RwResolvedDependencies the dependencies are loaded at"

	^ pins

]

{ #category : 'accessing' }
RwDependencyLoad >> project [
	"The top-level project being loaded"

	^ project

]

{ #category : 'loading' }
RwDependencyLoad >> recordLoad [
	"The project set read for this load has changed the image: record in the loaded project of each dependency that the top-level project requires it, and the pin it was loaded at. Only projects loaded as dependencies are written to; a project loaded outside dependency management is left as it is. A loaded project the top-level project required before, but no longer does, stays loaded and is reported (RwDependencyNoLongerRequiredNotification)."

	| projectName loadedProjects loaded required |
	projectName := project projectName.
	loadedProjects := Rowan image loadedProjects.
	required := Set new.
	handled
		do: [ :entry | 
			(Rowan image loadedProjectNamed: (entry at: 1) ifAbsent: [ nil ])
				ifNotNil: [ :loadedProject | 
					(entry at: 2) ifNotNil: [ :pinSpec | loadedProject dependencyPinSpec: pinSpec ].
					loadedProject requiredBy: projectName requirement: (entry at: 3).
					required add: loadedProject name ] ].
	"the pins this load did not reach, under a dependency used as it is, are required still"
	loaded := self loadedDependenciesIn: loadedProjects.
	pins pins
		do: [ :pin | 
			(handled includesKey: pin identity asLowercase)
				ifFalse: [ 
					(loaded at: pin identity asLowercase ifAbsent: [ nil ])
						ifNotNil: [ :loadedProject | 
							loadedProject
								requiredBy: projectName
								requirement:
									((loadedProject requirementOf: projectName)
										ifNil: [ 'pinned by the lock file of ' , projectName printString ]).
							required add: loadedProject name ] ] ].
	self class reportNoLongerRequiredBy: projectName except: required in: loadedProjects

]

{ #category : 'private' }
RwDependencyLoad >> reportKept: loadedProject at: loadedPin insteadOf: aPin requiredBy: projectNames [
	"loadedProject stays at loadedPin, which projectNames (other loaded top-level projects) require, although the lock file pins aPin"

	| text |
	text := WriteStream on: String new.
	text nextPutAll: loadedProject name printString , ' stays at ' , (self describePin: loadedPin) , ', which '.
	projectNames do: [ :each | text nextPutAll: each printString ] separatedBy: [ text nextPutAll: ', ' ].
	text
		nextPutAll:
			(projectNames size = 1
				ifTrue: [ ' requires' ]
				ifFalse: [ ' require' ]);
		nextPutAll: ', although the lock file of ' , project projectName printString , ' pins ' , (self describePin: aPin).
	RwDependencyKeptAtLoadedVersionNotification
		signalFor: loadedProject name
		requiredBy: projectNames asArray
		text: text contents

]

{ #category : 'private' }
RwDependencyLoad >> resolveFrom: previousPins update: identitiesOrNil [
	"Resolve the top-level dependencies, keeping previousPins (an RwResolvedDependencies) but for those identitiesOrNil names (all of them when nil)"

	^ (RwDependencyResolver source: source)
		projectName: project projectName;
		fixed: [ :dependency :declarer | (self checkProduct: dependency declaredBy: declarer) notNil ];
		update: identitiesOrNil;
		resolve: self topLevelDependencies previous: previousPins

]

{ #category : 'private' }
RwDependencyLoad >> setProject: aResolvedProject source: anRwDependencySource [

	| previous |
	self setUnresolvedProject: aResolvedProject source: anRwDependencySource.
	previous := RwResolvedDependencies readFrom: self lockFile.
	lockFileIsStale := (previous isSatisfiedBy: self topLevelDependencies of: project projectName) not.
	pins := lockFileIsStale
		ifTrue: [ self resolveFrom: previous update: #() ]
		ifFalse: [ previous ]

]

{ #category : 'private' }
RwDependencyLoad >> setUnresolvedProject: aResolvedProject source: anRwDependencySource [

	project := aResolvedProject.
	source := anRwDependencySource.
	checkouts := Dictionary new.
	handled := Dictionary new.
	projectNamesRoute := Set new.
	dependencyRoute := Dictionary new.
	builder := RwDependencyLoadSpecBuilder new

]

{ #category : 'private' }
RwDependencyLoad >> signalBothRoutesTo: aProjectName identity: identity [

	^ self
		error:
			'The project ' , aProjectName printString , ' is reached both through #projectNames and as the dependency '
				, identity printString , ' in #dependencies, in one load of ' , project projectName printString
				, '; use one or the other'

]

{ #category : 'accessing' }
RwDependencyLoad >> source [
	"The RwDependencySource the dependencies are resolved and checked out with"

	^ source

]

{ #category : 'private' }
RwDependencyLoad >> topLevelDependencies [
	"The top-level project's dependencies, whatever is loaded in the image, but those on a project the GemStone product ships, which every image has: those are checked here, and are not in the lock file"

	^ project dependencies reject: [ :each | (self checkProduct: each declaredBy: nil) notNil ]

]

{ #category : 'resolving' }
RwDependencyLoad >> update: identitiesOrNil [
	"Resolve the dependencies again from the lock file, letting those identitiesOrNil names (all of them when nil) move to the newest versions their requirements allow, for writeLockFile to write. Signal an Error for an identity that is neither a dependency nor in the lock file."

	pins := self resolveFrom: (RwResolvedDependencies readFrom: self lockFile) update: identitiesOrNil.
	lockFileIsStale := true

]

{ #category : 'private' }
RwDependencyLoad >> useOrLoad: reference dependency: dependency declaredBy: aResolvedProject into: loadSpecs byIdentity: byIdentity [
	"Use the dependency reference names as it is loaded, or add to loadSpecs what loads it at its pin"

	| key pin |
	key := reference identity asLowercase.
	pin := pins pinFor: reference identity.
	pin
		ifNil: [ 
			^ self
				error:
					aResolvedProject projectName printString , ' uses the dependency ' , reference identity printString
						, ', which the lock file ' , self lockFile pathString , ' does not pin' ].
	((byIdentity includesKey: key)
		ifTrue: [ nil ]
		ifFalse: [ self loadedProjectToUseFor: pin dependency: dependency declaredBy: aResolvedProject ])
		ifNil: [ 
			self
				addLoadSpecFor: pin
				reference: reference
				dependency: dependency
				declaredBy: aResolvedProject
				to: loadSpecs
				byIdentity: byIdentity ]
		ifNotNil: [ :loadedProject | 
			"used as it is"
			self noteDependency: pin identity projectName: loadedProject name.
			handled
				at: key
				ifAbsentPut: [ 
					{(loadedProject name).
					nil.
					(self describe: dependency declaredBy: aResolvedProject projectName)} ] ]

]

{ #category : 'private' }
RwDependencyLoad >> versionOfFixedProject: aLoadedProject [
	"The version of a project the GemStone product shipped, an RwSemanticVersionNumber, or nil if it is not known"

	aLoadedProject name = 'Rowan'
		ifTrue: [ ^ Rowan version ].
	^ aLoadedProject projectVersion ifNotNil: [ :version | version asRwSemanticVersionNumber ]

]

{ #category : 'loading' }
RwDependencyLoad >> writeLockFile [
	"Write the pins to the lock file if they were resolved, not read from it. Send this once the project set has been read and checked, so that a refused load leaves the lock file as it was. Nothing is written into a checkout the dependency source holds: it must stay as it was checked out."

	lockFileIsStale
		ifFalse: [ ^ self ].
	(source holdsCheckout: project repositoryRoot)
		ifTrue: [ ^ self ].
	pins writeTo: self lockFile.
	lockFileIsStale := false

]

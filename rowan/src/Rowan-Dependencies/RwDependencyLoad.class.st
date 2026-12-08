"
The dependencies of one load of a top-level project: the pins they are loaded at, and the load specs that load them.

The pins come from the top-level project's lock file, rowan/resolved.ston beside its project.ston. When there is none, or it no longer satisfies the project's #dependencies, the dependencies are resolved first, and the lock file is written (writeLockFile) once the project set has been read and checked, as bundle install does. Only the top-level project's lock file counts: a dependency's own dependencies are loaded at the pins the top-level lock file has for them.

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
		'handled'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject [
	"Answer the dependency load of aResolvedProject, the top-level project, with the source that RwDependencySourceNotification answers, or its default source if a handler answers nil"

	| notification |
	notification := RwDependencySourceNotification new
		projectRoot: aResolvedProject repositoryRoot;
		yourself.
	^ self
		forProject: aResolvedProject
		source: (notification signal ifNil: [ notification defaultAction ])

]

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject source: anRwDependencySource [
	"Answer the dependency load of aResolvedProject, the top-level project, resolving its dependencies first if the lock file does not satisfy them (see writeLockFile)"

	^ self basicNew
		setProject: aResolvedProject source: anRwDependencySource;
		yourself

]

{ #category : 'loading' }
RwDependencyLoad class >> recordLoadOf: aProjectSetDefinition [
	"aProjectSetDefinition has changed the image: record what the dependency loads attached to it loaded"

	(aProjectSetDefinition _attributes at: #'dependencyLoads' ifAbsent: [ #() ]) do: [ :each | each recordLoad ]

]

{ #category : 'loading' }
RwDependencyLoad >> attachTo: aProjectSetDefinition [
	"Attach the receiver to aProjectSetDefinition, read for it, so that its load is recorded (recordLoad) once the project set has changed the image. Answer aProjectSetDefinition."

	(aProjectSetDefinition _attributes at: #'dependencyLoads' ifAbsentPut: [ OrderedCollection new ]) add: self.
	^ aProjectSetDefinition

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
RwDependencyLoad >> describe: aDependency declaredBy: aResolvedProject [
	"What aResolvedProject (the top-level project or a dependency) requires of aDependency, in words"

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
	^ aResolvedProject projectName printString , ' needs ' , what , ' of ' , aDependency identity printString

]

{ #category : 'testing' }
RwDependencyLoad >> includesDependencyNamed: aProjectName [
	"True when aProjectName is the project name or identity of a dependency this load has made a load spec for"

	^ dependencyRoute includesKey: aProjectName asLowercase

]

{ #category : 'loading' }
RwDependencyLoad >> loadSpecsFor: references declaredBy: aResolvedProject [
	"Answer the load specs, one per dependency, that load what references (RwComponentDependencyReferences used by the components of aResolvedProject, the top-level project or a dependency) name, at the pins of the lock file. References to one dependency are loaded by one load spec, with the components of each."

	| loadSpecs byIdentity |
	loadSpecs := OrderedCollection new.
	byIdentity := Dictionary new.
	references
		do: [ :reference | 
			| key pin dependency loadSpec |
			key := reference identity asLowercase.
			pin := pins pinFor: reference identity.
			pin
				ifNil: [ 
					^ self
						error:
							aResolvedProject projectName printString , ' uses the dependency ' , reference identity printString
								, ', which the lock file ' , self lockFile pathString , ' does not pin' ].
			dependency := aResolvedProject dependencies
				detect: [ :each | each identity asLowercase = key ]
				ifNone: [ nil ].
			loadSpec := builder
				loadSpecFor: pin
				reference: reference
				checkout: (self checkoutFor: pin)
				loadSpecName: (dependency ifNotNil: [ :each | each loadSpecName ]).
			(byIdentity at: key ifAbsent: [ nil ])
				ifNil: [ 
					self noteDependency: pin identity projectName: loadSpec projectName.
					handled
						at: key
						ifAbsentPut: [ 
							{(loadSpec projectName).
							(pin asSpec).
							(self describe: dependency declaredBy: aResolvedProject)} ].
					byIdentity at: key put: loadSpec.
					loadSpecs add: loadSpec ]
				ifNotNil: [ :existing | existing addComponentNames: loadSpec componentNames ] ].
	^ loadSpecs asArray

]

{ #category : 'accessing' }
RwDependencyLoad >> lockFile [
	"rowan/resolved.ston, beside the top-level project's project.ston"

	^ (project repositoryRoot resolveString: project projectSpecFile) parent / 'resolved.ston'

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

{ #category : 'loading' }
RwDependencyLoad >> recordLoad [
	"The project set read for this load has changed the image: record in the loaded project of each dependency that the top-level project requires it, and the pin it was loaded at"

	| projectName |
	projectName := project projectName.
	handled
		do: [ :entry | 
			(Rowan image loadedProjectNamed: (entry at: 1) ifAbsent: [ nil ])
				ifNotNil: [ :loadedProject | 
					(entry at: 2) ifNotNil: [ :pinSpec | loadedProject dependencyPinSpec: pinSpec ].
					loadedProject requiredBy: projectName requirement: (entry at: 3) ] ]

]

{ #category : 'private' }
RwDependencyLoad >> setProject: aResolvedProject source: anRwDependencySource [

	| previous |
	project := aResolvedProject.
	source := anRwDependencySource.
	checkouts := Dictionary new.
	handled := Dictionary new.
	projectNamesRoute := Set new.
	dependencyRoute := Dictionary new.
	builder := RwDependencyLoadSpecBuilder new.
	previous := RwResolvedDependencies readFrom: self lockFile.
	lockFileIsStale := (previous isSatisfiedBy: project dependencies) not.
	pins := lockFileIsStale
		ifTrue: [ (RwDependencyResolver source: source) resolve: project dependencies previous: previous ]
		ifFalse: [ previous ]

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

{ #category : 'loading' }
RwDependencyLoad >> writeLockFile [
	"Write the pins to the lock file if they were resolved, not read from it. Send this once the project set has been read and checked, so that a refused load leaves the lock file as it was."

	lockFileIsStale
		ifFalse: [ ^ self ].
	pins writeTo: self lockFile.
	lockFileIsStale := false

]

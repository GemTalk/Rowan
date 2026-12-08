"
The dependencies of one load of a top-level project: the pins they are loaded at, and the load specs that load them.

The pins come from the top-level project's lock file, rowan/resolved.ston beside its project.ston. When there is none, or it no longer satisfies the project's #dependencies, the dependencies are resolved first and the lock file is written, as bundle install does. Only the top-level project's lock file counts: a dependency's own dependencies are loaded at the pins the top-level lock file has for them.

Each pinned commit is checked out by the dependency source (asked for once per load with RwDependencySourceNotification), into its cache, and RwDependencyLoadSpecBuilder makes the load spec that loads the dependency from that checkout. A pinned version whose tag now names another commit is refused.
"
Class {
	#name : 'RwDependencyLoad',
	#superclass : 'Object',
	#instVars : [
		'project',
		'source',
		'pins',
		'builder',
		'checkouts'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject [
	"Answer the dependency load of aResolvedProject, the top-level project, with the source that RwDependencySourceNotification answers"

	^ self
		forProject: aResolvedProject
		source:
			(RwDependencySourceNotification new
				projectRoot: aResolvedProject repositoryRoot;
				signal)

]

{ #category : 'instance creation' }
RwDependencyLoad class >> forProject: aResolvedProject source: anRwDependencySource [
	"Answer the dependency load of aResolvedProject, the top-level project, resolving its dependencies and writing its lock file first if the lock file does not satisfy them"

	^ self basicNew
		setProject: aResolvedProject source: anRwDependencySource;
		yourself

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

{ #category : 'accessing' }
RwDependencyLoad >> pins [
	"The RwResolvedDependencies the dependencies are loaded at"

	^ pins

]

{ #category : 'private' }
RwDependencyLoad >> setProject: aResolvedProject source: anRwDependencySource [

	| previous |
	project := aResolvedProject.
	source := anRwDependencySource.
	checkouts := Dictionary new.
	builder := RwDependencyLoadSpecBuilder new
		platformProperties: project loadSpecification _platformProperties;
		yourself.
	previous := RwResolvedDependencies readFrom: self lockFile.
	(previous isSatisfiedBy: project dependencies)
		ifTrue: [ ^ pins := previous ].
	pins := (RwDependencyResolver source: source) resolve: project dependencies previous: previous.
	pins writeTo: self lockFile

]


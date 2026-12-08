"
Builds the load specification (an RwLoadSpecificationV2) that loads a dependency from its checkout, as its pin in the lock file says.

It starts from the dependency's default load spec: the one in the #specsPath of its own project.ston whose #specName equals its project name, or the one #loadSpec names in the #dependencies entry. A component reference that names a component ('Lib/Core') loads just that component; a bare identity loads the spec's components. The spec's projectsHome and projectAlias point at the checkout, its gitUrl is the pin's url and its revision the pinned commit. A local pin's checkout is its directory, used as it is through a disk url.

Placement (symbol dictionary and the like) comes from the dependency's spec, except where the top-level project's load spec gives #platformProperties (see platformProperties:): those override it, property by property. Custom conditional attributes are the dependency's own; the top-level's are not passed down.
"
Class {
	#name : 'RwDependencyLoadSpecBuilder',
	#superclass : 'Object',
	#instVars : [
		'platformProperties'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> defaultLoadSpecIn: aDirectory for: aPin [
	"The load spec in aDirectory whose #specName equals its #projectName; signal an Error naming the dependency if there is not exactly one"

	| candidates |
	candidates := aDirectory exists
		ifTrue: [ 
			((aDirectory files select: [ :each | each extension = 'ston' ]) asSortedCollection: [ :a :b | a basename <= b basename ])
				collect: [ :each | RwSpecification fromFile: each pathString ] ]
		ifFalse: [ #() ].
	candidates := candidates
		select: [ :each | (each isKindOf: RwLoadSpecificationV2) and: [ each specName = each projectName ] ].
	candidates size = 1
		ifTrue: [ ^ candidates first ].
	^ self
		error:
			'The dependency ' , aPin identity printString , ' has '
				, (candidates isEmpty
						ifTrue: [ 'no default load spec' ]
						ifFalse: [ 'more than one default load spec' ]) , ' (one whose #specName is its #projectName) in '
				, aDirectory pathString

]

{ #category : 'building' }
RwDependencyLoadSpecBuilder >> loadSpecFor: aPin reference: aReference checkout: aDirectory [
	"Answer the load spec that loads what aReference (an RwComponentDependencyReference) names of the dependency pinned by aPin, from aDirectory, its checkout at the pinned commit"

	^ self
		loadSpecFor: aPin
		reference: aReference
		checkout: aDirectory
		loadSpecName: nil

]

{ #category : 'building' }
RwDependencyLoadSpecBuilder >> loadSpecFor: aPin reference: aReference checkout: aDirectory loadSpecName: aLoadSpecNameOrNil [
	"As loadSpecFor:reference:checkout:, starting from the load spec named aLoadSpecNameOrNil (the #loadSpec of the dependency's #dependencies entry) instead of the default one when it is not nil"

	| checkout specFileName specsDirectory loadSpec |
	checkout := aDirectory asFileReference.
	specFileName := #('rowan/project.ston' 'project.ston')
		detect: [ :each | (checkout resolveString: each) exists ]
		ifNone: [ 
			^ self
				error:
					'The dependency ' , aPin identity printString , ' has no rowan/project.ston or project.ston in '
						, checkout pathString ].
	specsDirectory := checkout
		resolveString: (RwSpecification fromFile: (checkout resolveString: specFileName) pathString) specsPath.
	loadSpec := aLoadSpecNameOrNil
		ifNil: [ self defaultLoadSpecIn: specsDirectory for: aPin ]
		ifNotNil: [ :name | self loadSpecNamed: name in: specsDirectory for: aPin ].
	aReference componentName ifNotNil: [ :name | loadSpec componentNames: {name} ].
	loadSpec
		projectSpecFile: specFileName;
		projectsHome: checkout parent;
		projectAlias: checkout basename;
		repositoryResolutionPolicy: nil.
	aPin isLocal
		ifTrue: [ 
			"a working checkout, used as it is"
			loadSpec diskUrl: 'file:' , checkout pathString ]
		ifFalse: [ 
			loadSpec
				gitUrl: aPin url;
				revision: aPin commit ].
	self overridePlatformPropertiesOf: loadSpec.
	^ loadSpec

]

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> loadSpecNamed: aString in: aDirectory for: aPin [

	| file loadSpec |
	file := aDirectory / (aString , '.ston').
	file exists
		ifFalse: [ 
			^ self
				error:
					'The dependency ' , aPin identity printString , ' has no load spec named ' , aString printString , ' in '
						, aDirectory pathString ].
	loadSpec := RwSpecification fromFile: file pathString.
	(loadSpec isKindOf: RwLoadSpecificationV2)
		ifFalse: [ ^ self error: 'The load spec ' , file pathString , ' of the dependency ' , aPin identity printString , ' is not a load spec' ].
	^ loadSpec

]

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> overridePlatformPropertiesOf: aLoadSpec [
	"The top-level load spec's platform properties win, property by property"

	platformProperties ifNil: [ ^ self ].
	platformProperties
		keysAndValuesDo: [ :platformName :userIdMap | 
			| targetUserIdMap |
			targetUserIdMap := aLoadSpec platformProperties at: platformName ifAbsentPut: [ Dictionary new ].
			userIdMap
				keysAndValuesDo: [ :userId :properties | 
					| targetProperties |
					targetProperties := targetUserIdMap at: userId ifAbsentPut: [ Dictionary new ].
					properties keysAndValuesDo: [ :key :value | targetProperties at: key put: value ] ] ]

]

{ #category : 'accessing' }
RwDependencyLoadSpecBuilder >> platformProperties: aDictionaryOrNil [
	"The #platformProperties of the top-level project's load spec, which override those of each dependency's load spec"

	platformProperties := aDictionaryOrNil

]

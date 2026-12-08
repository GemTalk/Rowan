"
Builds the load specification (an RwLoadSpecificationV2) that loads a dependency from its checkout, as its pin in the lock file says.

It starts from the dependency's default load spec: the one in the #specsPath of its own project.ston whose #specName equals its project name, or the one #loadSpec names in the #dependencies entry. A component reference that names a component ('Lib/Core') loads just that component; a bare identity loads the spec's components. The spec's projectsHome and projectAlias point at the checkout, its gitUrl is the pin's url and its revision the pinned commit. A local pin's checkout is its directory, used as it is through a disk url.

Placement (symbol dictionary and the like) and custom conditional attributes come from the dependency's own spec. The top-level project's load spec places the top-level project only: its #platformProperties and custom conditional attributes are not passed down.
"
Class {
	#name : 'RwDependencyLoadSpecBuilder',
	#superclass : 'Object',
	#category : 'Rowan-Dependencies'
}

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> defaultLoadSpecIn: aDirectory of: aDescription [
	"The load spec in aDirectory whose #specName equals its #projectName; signal an Error naming aDescription (the dependency or project) if there is not exactly one"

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
			aDescription , ' has '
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

	| checkout loadSpec |
	checkout := aDirectory asFileReference.
	loadSpec := self loadSpecIn: checkout named: aLoadSpecNameOrNil of: 'The dependency ' , aPin identity printString.
	aReference componentName ifNotNil: [ :name | loadSpec componentNames: {name} ].
	aPin isLocal
		ifTrue: [ 
			"a working checkout, used as it is"
			loadSpec diskUrl: 'file:' , checkout pathString ]
		ifFalse: [ 
			loadSpec
				gitUrl: aPin url;
				revision: aPin commit ].
	^ loadSpec

]

{ #category : 'building' }
RwDependencyLoadSpecBuilder >> loadSpecForProjectIn: aDirectory [
	"Answer the default load spec of the top-level project in aDirectory, which loads it from aDirectory as it is"

	| directory |
	directory := aDirectory asFileReference.
	^ (self loadSpecIn: directory named: nil of: 'The project in ' , directory pathString)
		diskUrl: 'file:' , directory pathString;
		yourself

]

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> loadSpecIn: aDirectory named: aLoadSpecNameOrNil of: aDescription [
	"The load spec named aLoadSpecNameOrNil, else the default one, of the project in aDirectory (aDescription: a dependency, or the top-level project), placed to load from aDirectory"

	| specFileName specsDirectory loadSpec |
	specFileName := #('rowan/project.ston' 'project.ston')
		detect: [ :each | (aDirectory resolveString: each) exists ]
		ifNone: [ ^ self error: aDescription , ' has no rowan/project.ston or project.ston in ' , aDirectory pathString ].
	specsDirectory := aDirectory
		resolveString: (RwSpecification fromFile: (aDirectory resolveString: specFileName) pathString) specsPath.
	loadSpec := aLoadSpecNameOrNil
		ifNil: [ self defaultLoadSpecIn: specsDirectory of: aDescription ]
		ifNotNil: [ :name | self loadSpecNamed: name in: specsDirectory of: aDescription ].
	loadSpec
		projectSpecFile: specFileName;
		projectsHome: aDirectory parent;
		projectAlias: aDirectory basename;
		repositoryResolutionPolicy: nil.
	^ loadSpec

]

{ #category : 'private' }
RwDependencyLoadSpecBuilder >> loadSpecNamed: aString in: aDirectory of: aDescription [

	| file loadSpec |
	file := aDirectory / (aString , '.ston').
	file exists
		ifFalse: [ 
			^ self
				error:
					aDescription , ' has no load spec named ' , aString printString , ' in '
						, aDirectory pathString ].
	loadSpec := RwSpecification fromFile: file pathString.
	(loadSpec isKindOf: RwLoadSpecificationV2)
		ifFalse: [ ^ self error: aDescription , '''s load spec file ' , file pathString , ' is not a load spec' ].
	^ loadSpec

]

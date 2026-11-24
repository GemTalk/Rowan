"
I record which source modules are loaded, as they were loaded, and which have changed in the image since.

Whoever loads source modules keeps me where its own registries are, and reports every load to me, whatever path the load took. That is the whole contract: if a load is not reported, I describe an image that does not exist. I am persistent, so the loader commits me with the load.

What I answer: what is loaded, what is dirty, and what loading a new version of a module would change.
"
Class {
	#name : 'RwSourceRegistry',
	#superclass : 'Object',
	#instVars : [
		'modules'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceRegistry class >> new [
	^ self basicNew
		_initialize;
		yourself
]

{ #category : 'private' }
RwSourceRegistry >> _initialize [
	modules := Dictionary new
]

{ #category : 'comparing' }
RwSourceRegistry >> changesToLoad: aSourceModule [
	"What loading aSourceModule would change: everything in it, when no module of its name is loaded"

	^ aSourceModule
		changesFrom:
			((modules at: aSourceModule name ifAbsent: [ nil ])
				ifNotNil: [ :loaded | loaded module ])
]

{ #category : 'querying' }
RwSourceRegistry >> dirtyModules [
	^ self loadedModules select: [ :loaded | loaded isDirty ]
]

{ #category : 'loading' }
RwSourceRegistry >> forget: aModuleName [
	"The module is no longer loaded"

	modules removeKey: aModuleName ifAbsent: [  ]
]

{ #category : 'querying' }
RwSourceRegistry >> loadedModuleNamed: aModuleName ifAbsent: absentBlock [
	^ modules at: aModuleName ifAbsent: absentBlock
]

{ #category : 'querying' }
RwSourceRegistry >> loadedModules [
	"Every loaded module, by name"

	^ (modules values asSortedCollection: [ :a :b | a name <= b name ]) asArray
]

{ #category : 'loading' }
RwSourceRegistry >> markDirty: aModuleName [
	"The module has changed in the image other than by loading it"

	(modules
		at: aModuleName
		ifAbsent: [ ^ self error: 'No source module named ' , aModuleName printString , ' is loaded' ])
		markDirty
]

{ #category : 'querying' }
RwSourceRegistry >> modulesInProject: aProjectName [
	^ self loadedModules
		select: [ :loaded | loaded module projectName = aProjectName ]
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoad: aSourceModule [
	"aSourceModule is now loaded, as it is, and not dirty"

	modules at: aSourceModule name put: (RwLoadedSourceModule for: aSourceModule)
]

"
I record which source modules are loaded, as they were loaded, and which have changed in the image since.

Whoever loads source modules keeps me where its own registries are, and reports every load to me, whatever path the load took. That is the whole contract: if a load is not reported, I describe an image that does not exist. I am persistent, so the loader commits me with the load.

What I answer: what is loaded, what is dirty and which definitions were edited in the image, and what loading a new version of a module would change. Module names are keys as Strings, whatever kind of string the loader passes, so names read from Unicode source compare in Unicode comparison mode.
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
	^ self on: Dictionary new
]

{ #category : 'instance creation' }
RwSourceRegistry class >> on: anEmptyDictionary [
	"A registry keeping its modules, by name, in anEmptyDictionary. A loader whose sessions record loads concurrently passes a reduced-conflict dictionary (RcKeyValueDictionary), so two sessions loading different modules both commit."

	^ self basicNew
		_modules: anEmptyDictionary;
		yourself
]

{ #category : 'private' }
RwSourceRegistry >> _loaded: aModuleName [
	^ modules
		at: aModuleName asString
		ifAbsent: [ self error: 'No source module named ' , aModuleName printString , ' is loaded' ]
]

{ #category : 'private' }
RwSourceRegistry >> _modules: aDictionary [
	modules := aDictionary
]

{ #category : 'comparing' }
RwSourceRegistry >> changesToLoad: aSourceModule [
	"What loading aSourceModule would change: everything in it, when no module of its name is loaded"

	^ aSourceModule
		changesFrom:
			((modules at: aSourceModule name asString ifAbsent: [ nil ])
				ifNotNil: [ :loaded | loaded module ])
]

{ #category : 'querying' }
RwSourceRegistry >> dirtyModules [
	^ self loadedModules select: [ :loaded | loaded isDirty ]
]

{ #category : 'querying' }
RwSourceRegistry >> editsIn: aModuleName [
	"How the image differs from the module as loaded, definition by definition (RwLoadedSourceModule >> edits)"

	^ (self _loaded: aModuleName) edits
]

{ #category : 'loading' }
RwSourceRegistry >> forget: aModuleName [
	"The module is no longer loaded"

	modules removeKey: aModuleName asString ifAbsent: [  ]
]

{ #category : 'querying' }
RwSourceRegistry >> loadedModuleNamed: aModuleName ifAbsent: absentBlock [
	^ modules at: aModuleName asString ifAbsent: absentBlock
]

{ #category : 'querying' }
RwSourceRegistry >> loadedModules [
	"Every loaded module, by name"

	^ (modules values asSortedCollection: [ :a :b | a name asString <= b name asString ]) asArray
]

{ #category : 'loading' }
RwSourceRegistry >> markDirty: aModuleName [
	"The module has changed in the image other than by loading it, in a way the loader cannot pin to a definition"

	(self _loaded: aModuleName) markDirty
]

{ #category : 'loading' }
RwSourceRegistry >> markEdited: aQualifiedName in: aModuleName text: aStringOrNil [
	"A definition of the module was changed or added in the image other than by loading it, and is now aStringOrNil (nil when the loader cannot say)"

	(self _loaded: aModuleName) markEdited: aQualifiedName text: aStringOrNil
]

{ #category : 'loading' }
RwSourceRegistry >> markRemoved: aQualifiedName in: aModuleName [
	"A definition of the module was removed from the image other than by loading it"

	(self _loaded: aModuleName) markRemoved: aQualifiedName
]

{ #category : 'querying' }
RwSourceRegistry >> modulesInProject: aProjectName [
	^ self loadedModules
		select: [ :loaded | loaded module projectName asString = aProjectName asString ]
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoad: aSourceModule [
	"aSourceModule is now loaded, as it is, and not dirty"

	modules at: aSourceModule name asString put: (RwLoadedSourceModule for: aSourceModule)
]

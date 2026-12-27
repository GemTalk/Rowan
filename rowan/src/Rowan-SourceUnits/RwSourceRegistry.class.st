"
I record which source modules are loaded, as they were loaded, and which have changed in the image since.

Whoever loads source modules keeps me where its own registries are, and reports every load to me, whatever path the load took. That is the whole contract: if a load is not reported, I describe an image that does not exist. I am persistent, so the loader commits me with the load.

What I answer: what is loaded, what is dirty and which definitions were edited in the image, what loading a new version of a module would change, what a loader built from a module, and which modules want loading again because one they depend on has changed.

A load is recorded with the names of the modules it depends on. Each loaded module has a generation: 1 at its first load, and one more each time it is loaded with another fingerprint or other dependencies, or after the generation of one of its dependencies moved. A module is current while its dependencies are at the generations it was recorded against. A dependency that was not loaded then is expected at generation 1, so the modules of a first load are recorded in any order. Module names are keys as Strings, whatever kind of string the loader passes, so names read from Unicode source compare in Unicode comparison mode.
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
RwSourceRegistry >> _generationOf: aModuleName among: tentativeGenerations [
	"The generation a dependency is at: the one it is about to have when it is in the set being recorded, 1 when it is not loaded, since that is the generation its first load will have"

	^ tentativeGenerations
		at: aModuleName
		ifAbsent: [
			(modules at: aModuleName ifAbsent: [ nil ])
				ifNil: [ 1 ]
				ifNotNil: [ :loaded | loaded generation ] ]
]

{ #category : 'private' }
RwSourceRegistry >> _load: aLoad changes: previous among: tentativeGenerations [
	"Whether recording aLoad in place of previous moves the module's generation: it has another fingerprint (or none to compare), other dependencies, or a dependency that is not at the generation previous was recorded against"

	| fingerprint |
	fingerprint := aLoad module fingerprint.
	(fingerprint isNil or: [ fingerprint ~= previous module fingerprint ])
		ifTrue: [ ^ true ].
	aLoad dependencies = previous dependencies
		ifFalse: [ ^ true ].
	previous dependencies
		with: previous _dependencyGenerations
		do: [ :each :expected |
			(self _generationOf: each among: tentativeGenerations) = expected
				ifFalse: [ ^ true ] ].
	^ false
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

{ #category : 'querying' }
RwSourceRegistry >> artifactOf: aModuleName [
	"What the module's loader built from it and recorded with the load, or nil (RwLoadedSourceModule >> artifact)"

	^ (self _loaded: aModuleName) artifact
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
RwSourceRegistry >> dependentsOf: aModuleName [
	"The loaded modules recorded as depending on the module named, by name. Every loaded module is looked at."

	| name |
	name := aModuleName asString.
	^ self loadedModules select: [ :loaded | loaded dependencies includes: name ]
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
	"The module is no longer loaded, and the modules that depend on it are not current until they are recorded again"

	| name |
	name := aModuleName asString.
	(modules removeKey: name ifAbsent: [ nil ]) ifNil: [ ^ self ].
	(self dependentsOf: name) do: [ :loaded | loaded _forgetDependency: name ]
]

{ #category : 'querying' }
RwSourceRegistry >> isCurrent: aModuleName [
	"Whether the module is loaded and each module it depends on is loaded at the generation this one was recorded against. One that is not wants loading again. Only its own dependencies are looked at: a dependency that is itself not current shows here once it has been recorded again."

	| loaded |
	loaded := modules at: aModuleName asString ifAbsent: [ ^ false ].
	loaded dependencies
		with: loaded _dependencyGenerations
		do: [ :each :expected |
			((modules at: each ifAbsent: [ ^ false ]) generation = expected)
				ifFalse: [ ^ false ] ].
	^ true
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
	"aSourceModule is now loaded, as it is, and not dirty. Answer its record."

	^ self recordLoad: aSourceModule dependencies: #() artifact: nil
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoad: aSourceModule artifact: anObject [
	"aSourceModule is now loaded, and anObject is what its loader built from it: kept with the load, answered by artifactOf:, and never read here"

	^ self recordLoad: aSourceModule dependencies: #() artifact: anObject
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoad: aSourceModule dependencies: moduleNames [
	"aSourceModule is now loaded, and depends on the modules named"

	^ self recordLoad: aSourceModule dependencies: moduleNames artifact: nil
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoad: aSourceModule dependencies: moduleNames artifact: anObject [
	"aSourceModule is now loaded, as it is, and not dirty. It depends on the modules named, loaded or not, and anObject is what its loader built from it. Its generation moves only if its fingerprint or its dependencies are not those of the load this one replaces, or a dependency's generation has moved since. Answer its record."

	| load |
	load := RwLoadedSourceModule for: aSourceModule dependencies: moduleNames artifact: anObject.
	self recordLoads: {load}.
	^ load
]

{ #category : 'loading' }
RwSourceRegistry >> recordLoads: someLoads [
	"Record a set of loads (RwLoadedSourceModule class >> for:dependencies:artifact:) together, each as recordLoad:dependencies:artifact: would. Modules that depend on each other in a cycle are recorded this way: their generations then move together, once, and each is recorded against the others as they now are. Recorded one at a time, each load of one would leave the others not current."

	| loads previous generations settled |
	loads := someLoads asArray.
	previous := loads collect: [ :load | modules at: load name asString ifAbsent: [ nil ] ].
	generations := Dictionary new.
	loads
		with: previous
		do: [ :load :old |
			generations
				at: load name asString
				put:
					(old
						ifNil: [ 1 ]
						ifNotNil: [ old generation ]) ].
	[
	settled := true.
	loads
		with: previous
		do: [ :load :old |
			(old notNil
				and: [
					(generations at: load name asString) = old generation
						and: [ self _load: load changes: old among: generations ] ])
				ifTrue: [
					generations at: load name asString put: old generation + 1.
					settled := false ] ].
	settled ] whileFalse.
	loads
		do: [ :load |
			load _generation: (generations at: load name asString).
			modules at: load name asString put: load ].
	loads
		do: [ :load |
			load
				_dependencyGenerations:
					(load dependencies collect: [ :each | self _generationOf: each among: generations ]) ]
]

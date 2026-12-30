"
I am a source module as it was loaded, and whether it has changed in the image since.

Dirty means the image no longer matches what was loaded, because code was changed some other way than by loading a file: typed into a session, say. A loader that knows which definition changed reports it (markEdited:text:, markRemoved:), and I keep it as a change from the loaded text, named as a diff names it, so a tool can say what differs and show it; one that does not know marks the whole module dirty. Loading the module again makes me clean.

Beside the module I keep what was recorded with the load: what its loader built from it (my artifact, which Rowan stores and never reads), the names of the modules it depends on, the names of the modules it refers to, and my generation, which moves when what I am built from changes and so tells a module that depends on mine that it wants loading again.

A reference is a link that is not a dependency: the module names another (imports it, includes it, calls into it), but what was built from it does not change when the other does. A reference never moves a generation and never makes a module not current, so it stays true through every later load of the module it names, and of mine while it names the same modules.

All of that is in my properties, one dictionary, where a loader may keep more under its own keys. A later need is then another key, not another instance variable: a registry kept in a stone does not follow a change of my shape.
"
Class {
	#name : 'RwLoadedSourceModule',
	#superclass : 'Object',
	#instVars : [
		'module',
		'isDirty',
		'edits',
		'properties'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwLoadedSourceModule class >> for: aSourceModule [
	^ self basicNew
		_module: aSourceModule;
		yourself
]

{ #category : 'instance creation' }
RwLoadedSourceModule class >> for: aSourceModule dependencies: moduleNames artifact: anObject [
	"A load of aSourceModule for a registry to record (RwSourceRegistry >> recordLoads:): the module depends on the modules named, and anObject is what its loader built from it, or nil"

	^ self
		for: aSourceModule
		dependencies: moduleNames
		references: #()
		artifact: anObject
]

{ #category : 'instance creation' }
RwLoadedSourceModule class >> for: aSourceModule dependencies: dependencyNames references: referenceNames artifact: anObject [
	"A load of aSourceModule for a registry to record (RwSourceRegistry >> recordLoads:): the module depends on the modules named by dependencyNames, refers to those named by referenceNames, and anObject is what its loader built from it, or nil"

	^ (self for: aSourceModule)
		_dependencies: dependencyNames references: referenceNames artifact: anObject;
		yourself
]

{ #category : 'private' }
RwLoadedSourceModule >> _dependencies: dependencyNames references: referenceNames artifact: anObject [
	dependencyNames isEmpty
		ifFalse: [ self propertyAt: #'dependencies' put: (dependencyNames collect: [ :each | each asString ]) asArray ].
	referenceNames isEmpty
		ifFalse: [ self propertyAt: #'references' put: (referenceNames collect: [ :each | each asString ]) asArray ].
	anObject ifNotNil: [ self propertyAt: #'artifact' put: anObject ]
]

{ #category : 'private' }
RwLoadedSourceModule >> _dependencyGenerations [
	"The generation I expect each of my dependencies to be at, in their order"

	^ self propertyAt: #'dependencyGenerations' ifAbsent: [ #() ]
]

{ #category : 'private' }
RwLoadedSourceModule >> _dependencyGenerations: anArray [
	anArray isEmpty
		ifFalse: [ self propertyAt: #'dependencyGenerations' put: anArray ]
]

{ #category : 'private' }
RwLoadedSourceModule >> _forgetDependency: aModuleName [
	"The dependency is no longer loaded. No module is ever at generation 0, so I am not current until I am recorded again, whatever is loaded under that name meanwhile."

	| expected |
	expected := self _dependencyGenerations copy.
	self dependencies
		doWithIndex: [ :each :index |
			each = aModuleName
				ifTrue: [ expected at: index put: 0 ] ].
	self _dependencyGenerations: expected
]

{ #category : 'private' }
RwLoadedSourceModule >> _forgetEditOf: aQualifiedName [
	edits ifNil: [ ^ self ].
	edits := edits reject: [ :change | change qualifiedName = aQualifiedName ]
]

{ #category : 'private' }
RwLoadedSourceModule >> _generation: anInteger [
	anInteger = 1
		ifFalse: [ self propertyAt: #'generation' put: anInteger ]
]

{ #category : 'private' }
RwLoadedSourceModule >> _module: aSourceModule [
	module := aSourceModule.
	isDirty := false.
	edits := nil
]

{ #category : 'private' }
RwLoadedSourceModule >> _noteEdit: aSourceChange [
	edits := (edits ifNil: [ #() ]) , {aSourceChange}
]

{ #category : 'private' }
RwLoadedSourceModule >> _text: aString sameAs: anotherString [
	"Compared as Unicode, so a String and a Unicode string of the same characters are the same text in either comparison mode"

	(aString isNil or: [ anotherString isNil ])
		ifTrue: [ ^ aString == anotherString ].
	^ aString asUnicodeString = anotherString asUnicodeString
]

{ #category : 'accessing' }
RwLoadedSourceModule >> artifact [
	"What my loader built from the module and recorded with the load (compiled code, a class, whatever it keeps), or nil. Rowan stores it and never reads it."

	^ self propertyAt: #'artifact' ifAbsent: [ nil ]
]

{ #category : 'accessing' }
RwLoadedSourceModule >> dependencies [
	"The names of the modules mine depends on, as my loader recorded them, in its order"

	^ self propertyAt: #'dependencies' ifAbsent: [ #() ]
]

{ #category : 'accessing' }
RwLoadedSourceModule >> edits [
	"How the image differs from the loaded module, definition by definition, in the order the definitions were first edited: a change for each edited definition, from its loaded text (nil for one the module does not have) to its text in the image (nil when it was removed, or when the loader could not say)"

	^ edits ifNil: [ #() ]
]

{ #category : 'accessing' }
RwLoadedSourceModule >> generation [
	"How many times what I am built from has changed, counting from 1: the registry moves it when the module is loaded again with another fingerprint or other dependencies, or after a dependency's generation moved, and at no other load"

	^ self propertyAt: #'generation' ifAbsent: [ 1 ]
]

{ #category : 'testing' }
RwLoadedSourceModule >> isDirty [
	^ isDirty == true or: [ self edits notEmpty ]
]

{ #category : 'dirty' }
RwLoadedSourceModule >> markDirty [
	isDirty := true
]

{ #category : 'dirty' }
RwLoadedSourceModule >> markEdited: aQualifiedName text: aStringOrNil [
	"The definition at aQualifiedName is now aStringOrNil in the image (nil when the loader cannot say). Its text back as loaded is no edit; when the module was loaded without its text, any edit is one."

	| name loaded |
	name := aQualifiedName asString.
	loaded := module segmentNamed: name ifAbsent: [ nil ].
	self _forgetEditOf: name.
	loaded
		ifNil: [
			self
				_noteEdit:
					(RwSourceChange
						kind: #'added'
						qualifiedName: name
						segmentKind: nil
						oldText: nil
						newText: aStringOrNil) ]
		ifNotNil: [
			| loadedText |
			loadedText := loaded fullText.
			(loadedText notNil and: [ self _text: loadedText sameAs: aStringOrNil ])
				ifFalse: [
					self
						_noteEdit:
							(RwSourceChange
								kind: #'changed'
								qualifiedName: name
								segmentKind: loaded kind
								oldText: loadedText
								newText: aStringOrNil) ] ]
]

{ #category : 'dirty' }
RwLoadedSourceModule >> markRemoved: aQualifiedName [
	"The definition at aQualifiedName is gone from the image. One the image had only added is no edit."

	| name |
	name := aQualifiedName asString.
	self _forgetEditOf: name.
	(module segmentNamed: name ifAbsent: [ nil ])
		ifNotNil: [ :loaded |
			self
				_noteEdit:
					(RwSourceChange
						kind: #'removed'
						qualifiedName: name
						segmentKind: loaded kind
						oldText: loaded fullText
						newText: nil) ]
]

{ #category : 'accessing' }
RwLoadedSourceModule >> module [
	"The module as it was loaded"

	^ module
]

{ #category : 'accessing' }
RwLoadedSourceModule >> name [
	^ module name
]

{ #category : 'printing' }
RwLoadedSourceModule >> printOn: aStream [
	aStream
		nextPutAll: self class name;
		nextPutAll: '(';
		nextPutAll: self name.
	self isDirty ifTrue: [ aStream nextPutAll: ', dirty' ].
	aStream nextPutAll: ')'
]

{ #category : 'accessing' }
RwLoadedSourceModule >> propertyAt: aSymbol ifAbsent: aBlock [
	properties ifNil: [ ^ aBlock value ].
	^ properties at: aSymbol ifAbsent: aBlock
]

{ #category : 'accessing' }
RwLoadedSourceModule >> propertyAt: aSymbol put: anObject [
	"Keep anObject with this load under aSymbol. A loader may keep what it likes here under its own keys; #artifact, #dependencies, #dependencyGenerations, #generation and #references are the registry's."

	properties ifNil: [ properties := IdentityKeyValueDictionary new: 5 ].
	^ properties at: aSymbol put: anObject
]

{ #category : 'accessing' }
RwLoadedSourceModule >> references [
	"The names of the modules mine refers to without depending on them, as my loader recorded them, in its order. They are kept as recorded whatever is loaded or forgotten under those names."

	^ self propertyAt: #'references' ifAbsent: [ #() ]
]

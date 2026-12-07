"
I am a source module as it was loaded, and whether it has changed in the image since.

Dirty means the image no longer matches what was loaded, because code was changed some other way than by loading a file: typed into a session, say. A loader that knows which definition changed reports it (markEdited:text:, markRemoved:), and I keep it as a change from the loaded text, named as a diff names it, so a tool can say what differs and show it; one that does not know marks the whole module dirty. Loading the module again makes me clean.
"
Class {
	#name : 'RwLoadedSourceModule',
	#superclass : 'Object',
	#instVars : [
		'module',
		'isDirty',
		'edits'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwLoadedSourceModule class >> for: aSourceModule [
	^ self basicNew
		_module: aSourceModule;
		yourself
]

{ #category : 'private' }
RwLoadedSourceModule >> _forgetEditOf: aQualifiedName [
	edits ifNil: [ ^ self ].
	edits := edits reject: [ :change | change qualifiedName = aQualifiedName ]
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
RwLoadedSourceModule >> edits [
	"How the image differs from the loaded module, definition by definition, in the order the definitions were first edited: a change for each edited definition, from its loaded text (nil for one the module does not have) to its text in the image (nil when it was removed, or when the loader could not say)"

	^ edits ifNil: [ #() ]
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
	"The definition at aQualifiedName is now aStringOrNil in the image (nil when the loader cannot say). Its text back as loaded is no edit."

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
						oldText: nil
						newText: aStringOrNil) ]
		ifNotNil: [
			(self _text: loaded fullText sameAs: aStringOrNil)
				ifFalse: [
					self
						_noteEdit:
							(RwSourceChange
								kind: #'changed'
								qualifiedName: name
								oldText: loaded fullText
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

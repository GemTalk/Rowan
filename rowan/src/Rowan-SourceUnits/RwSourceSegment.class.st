"
I am one piece of a source module, in file order: a statement, a function, a class, a method.

My parts are the text I am made of, in order: strings that are my own text, and segments nested in me (a class's methods). Writing every part in order gives my text exactly, comments and blank lines included, so a module written from its segments is the file it was read from.

A named segment is known by its name among its siblings, and a later sibling of the same name (a second assignment to x at the top of a module, a property's setter after its getter) by its count among them as well: x, then x#2. An unnamed one (a statement) is known by its position among its unnamed siblings: statement 1, statement 2.
"
Class {
	#name : 'RwSourceSegment',
	#superclass : 'Object',
	#instVars : [
		'kind',
		'name',
		'parts'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceSegment class >> kind: aSymbol name: aStringOrNil parts: aCollection [
	^ self basicNew
		_kind: aSymbol name: aStringOrNil parts: aCollection asArray;
		yourself
]

{ #category : 'private' }
RwSourceSegment >> _kind: aSymbol name: aStringOrNil parts: anArray [
	kind := aSymbol.
	name := aStringOrNil.
	parts := anArray
]

{ #category : 'private' }
RwSourceSegment >> _textSpecies [
	"The class of the first text I hold, so text built from me is the same kind of string as the source it came from (a Unicode7 source gives Unicode7, which widens itself as wider characters are added). String when I hold no text."

	^ self _textSpeciesIfNone: [ String ]
]

{ #category : 'private' }
RwSourceSegment >> _textSpeciesIfNone: aBlock [
	parts
		do: [ :part |
			(part isKindOf: RwSourceSegment)
				ifTrue: [ (part _textSpeciesIfNone: [ nil ]) ifNotNil: [ :species | ^ species ] ]
				ifFalse: [ ^ part species ] ].
	^ aBlock value
]

{ #category : 'writing' }
RwSourceSegment >> _writeOn: aStream [
	parts
		do: [ :part |
			(part isKindOf: RwSourceSegment)
				ifTrue: [ part _writeOn: aStream ]
				ifFalse: [ aStream nextPutAll: part ] ]
]

{ #category : 'accessing' }
RwSourceSegment >> children [
	"The segments nested in me, in order"

	^ parts select: [ :part | part isKindOf: RwSourceSegment ]
]

{ #category : 'accessing' }
RwSourceSegment >> fullText [
	"My text, with the text of the segments nested in me"

	| stream |
	stream := WriteStream on: self _textSpecies new.
	self _writeOn: stream.
	^ stream contents
]

{ #category : 'testing' }
RwSourceSegment >> isNamed [
	^ name notNil
]

{ #category : 'accessing' }
RwSourceSegment >> kind [
	^ kind
]

{ #category : 'accessing' }
RwSourceSegment >> name [
	^ name
]

{ #category : 'accessing' }
RwSourceSegment >> ownText [
	"My text without the segments nested in me: a class's header and body, but not its methods"

	| stream |
	stream := WriteStream on: self _textSpecies new.
	parts
		do: [ :part |
			(part isKindOf: RwSourceSegment)
				ifFalse: [ stream nextPutAll: part ] ].
	^ stream contents
]

{ #category : 'accessing' }
RwSourceSegment >> parts [
	^ parts
]

{ #category : 'printing' }
RwSourceSegment >> printOn: aStream [
	aStream
		nextPutAll: self class name;
		nextPutAll: '(';
		nextPutAll: kind printString.
	name ifNotNil: [ aStream space; nextPutAll: name ].
	aStream nextPutAll: ')'
]

"
I am one piece of a source module, in file order: a statement, a function, a class, a method.

My parts are the text I am made of, in order: strings that are my own text, and segments nested in me (a class's methods). Writing every part in order gives my text exactly, comments and blank lines included, so a module written from its segments is the file it was read from.

A named segment is known by its name among its siblings, and a later sibling of the same name (a second assignment to x at the top of a module, a property's setter after its getter) by its count among them as well: x, then x#2. An unnamed one (a statement) is known by its position among its unnamed siblings: statement 1, statement 2.

I may be kept without my text, to save its space: then I hold a fingerprint of my own text, as my loader computes it, and the segments nested in me, and answer nil for text. Two segments are compared by their text when both have it and by their fingerprints when one does not, so a loader that keeps modules without text gives the segments it reads a fingerprint too.
"
Class {
	#name : 'RwSourceSegment',
	#superclass : 'Object',
	#instVars : [
		'kind',
		'name',
		'parts',
		'fingerprint',
		'hasText'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceSegment class >> kind: aSymbol name: aStringOrNil fingerprint: aString children: aCollection [
	"A segment kept without its text: aString is the fingerprint of its own text, as its loader computes it, and aCollection the segments nested in it"

	^ self basicNew
		_kind: aSymbol name: aStringOrNil fingerprint: aString children: aCollection asArray;
		yourself
]

{ #category : 'instance creation' }
RwSourceSegment class >> kind: aSymbol name: aStringOrNil parts: aCollection [
	^ self basicNew
		_kind: aSymbol name: aStringOrNil parts: aCollection asArray;
		yourself
]

{ #category : 'private' }
RwSourceSegment >> _kind: aSymbol name: aStringOrNil fingerprint: aString children: anArray [
	kind := aSymbol.
	name := aStringOrNil.
	fingerprint := aString.
	parts := anArray.
	hasText := false
]

{ #category : 'private' }
RwSourceSegment >> _kind: aSymbol name: aStringOrNil parts: anArray [
	kind := aSymbol.
	name := aStringOrNil.
	parts := anArray
]

{ #category : 'private' }
RwSourceSegment >> _sameOwnTextAs: aSegment [
	"Compared as text when both of us have it. Otherwise by fingerprint, and then one of us without a fingerprint cannot be said to be the same."

	(self hasText and: [ aSegment hasText ])
		ifTrue: [ ^ self ownText = aSegment ownText ].
	^ fingerprint notNil and: [ fingerprint = aSegment fingerprint ]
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
RwSourceSegment >> fingerprint [
	"The fingerprint of my own text, without the segments nested in me, as my loader computes it; nil when it gave none"

	^ fingerprint
]

{ #category : 'accessing' }
RwSourceSegment >> fingerprint: aString [
	"A segment with its text needs a fingerprint only to be compared with one kept without"

	fingerprint := aString
]

{ #category : 'accessing' }
RwSourceSegment >> fullText [
	"My text, with the text of the segments nested in me; nil when I, or one of them, was kept without text"

	| stream |
	self hasFullText
		ifFalse: [ ^ nil ].
	stream := WriteStream on: self _textSpecies new.
	self _writeOn: stream.
	^ stream contents
]

{ #category : 'testing' }
RwSourceSegment >> hasFullText [
	"Whether I and every segment nested in me were kept with text"

	^ self hasText and: [ self children allSatisfy: [ :each | each hasFullText ] ]
]

{ #category : 'testing' }
RwSourceSegment >> hasText [
	"false when I was kept without my text, as a fingerprint of it"

	^ hasText ~~ false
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
	"My text without the segments nested in me: a class's header and body, but not its methods; nil when I was kept without text"

	| stream |
	self hasText
		ifFalse: [ ^ nil ].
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

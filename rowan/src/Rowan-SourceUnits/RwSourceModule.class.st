"
I am a source file as a module: the segments it is made of, in file order, and where it came from.

I know nothing about any language. A format reads a file into my segments; whoever loads the module decides what loading means. My segments written in order are the file exactly.

A loader may keep me without the text, as segments that hold a fingerprint in its place (RwSourceSegment class >> kind:name:fingerprint:children:). I still say which definition a newer version changes; a change then has no text on my side.

Where I came from: the path I was read from, a fingerprint of that file's contents as the loader computes it, and the commit the file was at, when it is in a repository. The project I belong to is a name; projects are inferred by whoever reads me.
"
Class {
	#name : 'RwSourceModule',
	#superclass : 'Object',
	#instVars : [
		'name',
		'projectName',
		'formatName',
		'path',
		'fingerprint',
		'commitId',
		'segments'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'private' }
RwSourceModule class >> _changesFrom: oldSegments to: newSegments prefix: prefix into: changes [
	| oldKeyed oldByKey newKeyed newByKey |
	oldKeyed := self _keyed: oldSegments.
	oldByKey := Dictionary new.
	oldKeyed do: [ :assoc | oldByKey at: assoc key put: assoc value ].
	newKeyed := self _keyed: newSegments.
	newByKey := Dictionary new.
	newKeyed do: [ :assoc | newByKey at: assoc key put: assoc value ].
	newKeyed
		do: [ :assoc |
			| qualifiedName newSegment oldSegment |
			qualifiedName := self _qualify: assoc key under: prefix.
			newSegment := assoc value.
			oldSegment := oldByKey at: assoc key ifAbsent: [ nil ].
			oldSegment
				ifNil: [
					changes
						add:
							(RwSourceChange
								kind: #'added'
								qualifiedName: qualifiedName
								segmentKind: newSegment kind
								oldText: nil
								newText: newSegment fullText) ]
				ifNotNil: [
					(oldSegment _sameOwnTextAs: newSegment)
						ifFalse: [
							changes
								add:
									(RwSourceChange
										kind: #'changed'
										qualifiedName: qualifiedName
										segmentKind: newSegment kind
										oldText: oldSegment fullText
										newText: newSegment fullText) ].
					self
						_changesFrom: oldSegment children
						to: newSegment children
						prefix: qualifiedName
						into: changes ] ].
	oldKeyed
		do: [ :assoc |
			(newByKey includesKey: assoc key)
				ifFalse: [
					changes
						add:
							(RwSourceChange
								kind: #'removed'
								qualifiedName: (self _qualify: assoc key under: prefix)
								segmentKind: assoc value kind
								oldText: assoc value fullText
								newText: nil) ] ].
	^ changes
]

{ #category : 'private' }
RwSourceModule class >> _keyed: segments [
	"key -> segment for each segment, in order. A named segment's key is its name, and a later sibling of the same name is name#2, then name#3, so no two named siblings share a key; an unnamed one is 'statement N', counting unnamed siblings only. Keys are Strings, so a name read from Unicode source compares with them in Unicode comparison mode"

	| statementCount used |
	statementCount := 0.
	used := Set new.
	^ segments
		collect: [ :segment |
			| key |
			segment isNamed
				ifTrue: [
					| count |
					key := segment name asString.
					count := 1.
					[ used includes: key ]
						whileTrue: [
							count := count + 1.
							key := segment name asString , '#' , count printString ] ]
				ifFalse: [
					statementCount := statementCount + 1.
					key := 'statement ' , statementCount printString ].
			used add: key.
			key -> segment ]
]

{ #category : 'private' }
RwSourceModule class >> _qualify: key under: prefix [
	^ prefix isEmpty
		ifTrue: [ key ]
		ifFalse: [ prefix , '.' , key ]
]

{ #category : 'private' }
RwSourceModule class >> _segmentNamed: aQualifiedName in: someSegments prefix: prefix ifAbsent: absentBlock [
	"A name may itself hold a dot (config.debug beside config), so a segment here whose whole name is the rest of aQualifiedName is found before any path through one of its siblings"

	| keyed |
	keyed := self _keyed: someSegments.
	keyed
		do: [ :assoc |
			(self _qualify: assoc key under: prefix) = aQualifiedName
				ifTrue: [ ^ assoc value ] ].
	keyed
		do: [ :assoc |
			| qualifiedName |
			qualifiedName := self _qualify: assoc key under: prefix.
			(aQualifiedName size > qualifiedName size
				and: [ (aQualifiedName copyFrom: 1 to: qualifiedName size + 1) = (qualifiedName , '.') ])
				ifTrue: [
					(self
						_segmentNamed: aQualifiedName
						in: assoc value children
						prefix: qualifiedName
						ifAbsent: [ nil ]) ifNotNil: [ :found | ^ found ] ] ].
	^ absentBlock value
]

{ #category : 'instance creation' }
RwSourceModule class >> named: aString segments: aCollection [
	^ self basicNew
		_name: aString segments: aCollection asArray;
		yourself
]

{ #category : 'private' }
RwSourceModule >> _name: aString segments: anArray [
	name := aString.
	segments := anArray
]

{ #category : 'comparing' }
RwSourceModule >> changesFrom: anOlderModule [
	"What differs between anOlderModule and me, segment by segment, in my order with removals last"

	^ self class
		_changesFrom:
			(anOlderModule
				ifNil: [ #() ]
				ifNotNil: [ :older | older segments ])
		to: segments
		prefix: ''
		into: OrderedCollection new
]

{ #category : 'accessing' }
RwSourceModule >> commitId [
	^ commitId
]

{ #category : 'accessing' }
RwSourceModule >> commitId: aStringOrNil [
	commitId := aStringOrNil
]

{ #category : 'accessing' }
RwSourceModule >> fingerprint [
	^ fingerprint
]

{ #category : 'accessing' }
RwSourceModule >> fingerprint: aString [
	fingerprint := aString
]

{ #category : 'accessing' }
RwSourceModule >> formatName [
	^ formatName
]

{ #category : 'accessing' }
RwSourceModule >> formatName: aString [
	formatName := aString
]

{ #category : 'accessing' }
RwSourceModule >> fullText [
	"The file I was read from, exactly; nil when a segment of mine was kept without its text"

	| stream |
	(segments allSatisfy: [ :segment | segment hasFullText ])
		ifFalse: [ ^ nil ].
	stream := WriteStream
		on:
			(segments isEmpty
				ifTrue: [ String new ]
				ifFalse: [ segments first _textSpecies new ]).
	segments do: [ :segment | segment _writeOn: stream ].
	^ stream contents
]

{ #category : 'accessing' }
RwSourceModule >> name [
	^ name
]

{ #category : 'accessing' }
RwSourceModule >> path [
	^ path
]

{ #category : 'accessing' }
RwSourceModule >> path: aString [
	path := aString
]

{ #category : 'printing' }
RwSourceModule >> printOn: aStream [
	aStream
		nextPutAll: self class name;
		nextPutAll: '(';
		nextPutAll: name;
		nextPutAll: ')'
]

{ #category : 'accessing' }
RwSourceModule >> projectName [
	^ projectName
]

{ #category : 'accessing' }
RwSourceModule >> projectName: aString [
	projectName := aString
]

{ #category : 'accessing' }
RwSourceModule >> segmentNamed: aQualifiedName ifAbsent: absentBlock [
	"The segment at aQualifiedName, its path from the top of the module as a change names it (Policy.renew, statement 3). Where the path can be read two ways, the segment with the longer name nearer the top is the one: config.debug is the segment of that name beside config, before it is debug inside config."

	^ self class
		_segmentNamed: aQualifiedName asString
		in: segments
		prefix: ''
		ifAbsent: absentBlock
]

{ #category : 'accessing' }
RwSourceModule >> segments [
	^ segments
]

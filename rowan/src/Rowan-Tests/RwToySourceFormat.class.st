"
A made-up language, just enough like Python to exercise source modules without depending on any real one.

A line starting in column 0 that is not blank and not a # comment begins a segment: `def name` a function, `class Name` a class, anything else a statement. The segment runs to the next such line; blank lines and column-0 comments just before that line belong to the segment it begins. Inside a class, an indented `def name` begins a method, which runs to the next one.
"
Class {
	#name : 'RwToySourceFormat',
	#superclass : 'Object',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwToySourceFormat class >> _classSegmentFrom: lines named: className [
	| parts own method methodName headerSeen |
	parts := OrderedCollection new.
	own := OrderedCollection new.
	headerSeen := false.
	lines
		do: [ :line |
			| startsMethod |
			startsMethod := headerSeen and: [ (self _methodStartIn: line) notNil ].
			(self _isColumnZeroCode: line)
				ifTrue: [ headerSeen := true ].
			startsMethod
				ifTrue: [
					method
						ifNil: [ parts add: (self _join: own) ]
						ifNotNil: [ parts add: (RwSourceSegment kind: #'method' name: methodName parts: {(self _join: method)}) ].
					method := OrderedCollection with: line.
					methodName := self _methodStartIn: line ]
				ifFalse: [
					method
						ifNil: [ own add: line ]
						ifNotNil: [ method add: line ] ] ].
	method
		ifNil: [ parts add: (self _join: own) ]
		ifNotNil: [ parts add: (RwSourceSegment kind: #'method' name: methodName parts: {(self _join: method)}) ].
	^ RwSourceSegment kind: #'class' name: className parts: parts
]

{ #category : 'private' }
RwToySourceFormat class >> _indentOf: line [
	| count |
	count := 0.
	[ count < line size and: [ (line at: count + 1) isSeparator and: [ (line at: count + 1) ~= Character lf ] ] ]
		whileTrue: [ count := count + 1 ].
	^ count
]

{ #category : 'private' }
RwToySourceFormat class >> _isColumnZeroCode: line [
	^ (self _isTrivia: line) not and: [ line first isSeparator not ]
]

{ #category : 'private' }
RwToySourceFormat class >> _isTrivia: line [
	"blank, or a comment in column 0"

	(line detect: [ :char | char isSeparator not ] ifNone: [ nil ]) isNil
		ifTrue: [ ^ true ].
	^ line first = $#
]

{ #category : 'private' }
RwToySourceFormat class >> _join: lines [
	| stream |
	stream := WriteStream on: (lines isEmpty ifTrue: [ String new ] ifFalse: [ lines first species new ]).
	lines do: [ :line | stream nextPutAll: line ].
	^ stream contents
]

{ #category : 'private' }
RwToySourceFormat class >> _line: line begins: prefix [
	"compared as Strings: in Unicode comparison mode a Unicode7 line cannot be compared with a String prefix"
	^ line size >= prefix size and: [ (line copyFrom: 1 to: prefix size) asString = prefix asString ]
]

{ #category : 'private' }
RwToySourceFormat class >> _linesOf: aString [
	"Each line with its line feed, except a last line that has none"

	| lines stream |
	lines := OrderedCollection new.
	stream := ReadStream on: aString.
	[ stream atEnd ]
		whileFalse: [
			| line |
			line := stream upTo: Character lf.
			(stream atEnd and: [ aString last ~= Character lf ])
				ifFalse: [ line := line copyWith: Character lf ].
			lines add: line ].
	^ lines
]

{ #category : 'private' }
RwToySourceFormat class >> _methodStartIn: line [
	"the method's name, when line begins one, else nil"

	| trimmed |
	(line isEmpty or: [ line first isSeparator not ])
		ifTrue: [ ^ nil ].
	trimmed := line copyFrom: (self _indentOf: line) + 1 to: line size.
	^ (self _line: trimmed begins: 'def ')
		ifTrue: [ self _wordIn: trimmed after: 'def ' ]
		ifFalse: [ nil ]
]

{ #category : 'private' }
RwToySourceFormat class >> _segmentFrom: lines [
	| header kind segmentName |
	header := lines detect: [ :line | self _isColumnZeroCode: line ].
	(self _line: header begins: 'class ')
		ifTrue: [ ^ self _classSegmentFrom: lines named: (self _wordIn: header after: 'class ') ].
	(self _line: header begins: 'def ')
		ifTrue: [
			kind := #'function'.
			segmentName := self _wordIn: header after: 'def ' ]
		ifFalse: [ kind := #'statement' ].
	^ RwSourceSegment kind: kind name: segmentName parts: {(self _join: lines)}
]

{ #category : 'private' }
RwToySourceFormat class >> _segmentsFrom: groups trailing: pending [
	"pending is what follows the last segment's code: blank lines and comments, which stay with it. With no code at all, it is one statement"

	groups isEmpty
		ifTrue: [
			^ pending isEmpty
				ifTrue: [ #() ]
				ifFalse: [ {(RwSourceSegment kind: #'statement' name: nil parts: {(self _join: pending)})} ] ].
	groups last addAll: pending.
	^ groups collect: [ :lines | self _segmentFrom: lines ]
]

{ #category : 'private' }
RwToySourceFormat class >> _wordIn: line after: prefix [
	| stream word |
	stream := ReadStream on: (line copyFrom: prefix size + 1 to: line size).
	word := WriteStream on: String new.
	[ stream atEnd not and: [ stream peek isAlphaNumeric or: [ stream peek = $_ ] ] ]
		whileTrue: [ word nextPut: stream next ].
	^ word contents
]

{ #category : 'reading' }
RwToySourceFormat class >> moduleNamed: aName from: aString [
	| groups current pending |
	groups := OrderedCollection new.
	pending := OrderedCollection new.
	(self _linesOf: aString)
		do: [ :line |
			(self _isColumnZeroCode: line)
				ifTrue: [
					current
						ifNotNil: [
							"blank lines and comments just before this line belong to it, not to the segment before; the header is never trivia, so this stops there"
							[ self _isTrivia: current last ]
								whileTrue: [ pending addFirst: current removeLast ] ].
					current := OrderedCollection new.
					current addAll: pending.
					pending := OrderedCollection new.
					current add: line.
					groups add: current ]
				ifFalse: [
					current
						ifNil: [ pending add: line ]
						ifNotNil: [ current add: line ] ] ].
	^ (RwSourceModule named: aName segments: (self _segmentsFrom: groups trailing: pending))
		formatName: 'toy';
		yourself
]

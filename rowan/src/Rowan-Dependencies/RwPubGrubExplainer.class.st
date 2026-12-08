"
Explains why the PubGrub solver (RwPubGrubSolver) failed: given the incompatibility that proves no solution exists, it writes its derivation graph as lines of text, one per derived incompatibility, each saying why it holds. A line that is referred to again later is numbered, as in (1).

This follows the error reporting of Natalie Weizenbaum's description of PubGrub (dart-lang/pub doc/solver.md) and its implementation in dart-lang/pub (lib/src/solver/failure.dart).
"
Class {
	#name : 'RwPubGrubExplainer',
	#superclass : 'Object',
	#instVars : [
		'root',
		'derivations',
		'lines',
		'lineNumbers'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubExplainer class >> explain: anRwPubGrubIncompatibility [

	^ self new explain: anRwPubGrubIncompatibility

]

{ #category : 'private' }
RwPubGrubExplainer >> countDerivations: anRwPubGrubIncompatibility [
	"Count, for each incompatibility in the graph, how many incompatibilities it is a cause of"

	(derivations includesKey: anRwPubGrubIncompatibility)
		ifTrue: [ ^ derivations at: anRwPubGrubIncompatibility put: (derivations at: anRwPubGrubIncompatibility) + 1 ].
	derivations at: anRwPubGrubIncompatibility put: 1.
	anRwPubGrubIncompatibility isDerived
		ifTrue: [ anRwPubGrubIncompatibility causes do: [ :each | self countDerivations: each ] ]

]

{ #category : 'explaining' }
RwPubGrubExplainer >> explain: anRwPubGrubIncompatibility [
	"Answer the explanation, a String of lines"

	root := anRwPubGrubIncompatibility.
	derivations := IdentityDictionary new.
	lines := OrderedCollection new.
	lineNumbers := IdentityDictionary new.
	self countDerivations: root.
	root isDerived
		ifTrue: [ self visit: root conclusion: false ]
		ifFalse: [ self write: root message: 'Because ' , root description , ', the dependencies cannot be resolved.' numbered: false ].
	^ self text

]

{ #category : 'private' }
RwPubGrubExplainer >> isCollapsible: anRwPubGrubIncompatibility [
	"True when anRwPubGrubIncompatibility is a cause of one other, was derived from one derived and one external incompatibility, and its derived cause has no line number"

	| causeA causeB |
	(derivations at: anRwPubGrubIncompatibility) > 1
		ifTrue: [ ^ false ].
	causeA := anRwPubGrubIncompatibility causes first.
	causeB := anRwPubGrubIncompatibility causes last.
	causeA isDerived = causeB isDerived
		ifTrue: [ ^ false ].
	^ (lineNumbers includesKey: (causeA isDerived ifTrue: [ causeA ] ifFalse: [ causeB ])) not

]

{ #category : 'private' }
RwPubGrubExplainer >> isSingleLine: anRwPubGrubIncompatibility [
	"True when both causes of anRwPubGrubIncompatibility are external"

	^ (anRwPubGrubIncompatibility causes anySatisfy: [ :each | each isDerived ]) not

]

{ #category : 'private' }
RwPubGrubExplainer >> text [

	| padding stream lastWasEmpty |
	padding := lineNumbers isEmpty
		ifTrue: [ 0 ]
		ifFalse: [ ('(' , (lineNumbers values inject: 0 into: [ :max :each | max max: each ]) printString , ') ') size ].
	stream := WriteStream on: String new.
	lastWasEmpty := false.
	lines
		do: [ :line | 
			| message number |
			message := line first.
			number := line last.
			message isEmpty
				ifTrue: [ 
					lastWasEmpty
						ifFalse: [ stream nextPut: Character lf ].
					lastWasEmpty := true ]
				ifFalse: [ 
					| prefix |
					lastWasEmpty := false.
					prefix := number ifNil: [ '' ] ifNotNil: [ '(' , number printString , ') ' ].
					[ prefix size < padding ] whileTrue: [ prefix := prefix , ' ' ].
					stream
						nextPutAll: prefix;
						nextPutAll: message;
						nextPut: Character lf ] ].
	^ stream contents trimSeparators

]

{ #category : 'private' }
RwPubGrubExplainer >> visit: anRwPubGrubIncompatibility conclusion: isConclusion [
	"Write the lines explaining anRwPubGrubIncompatibility, a derived incompatibility"

	| numbered conjunction description first second |
	numbered := isConclusion or: [ (derivations at: anRwPubGrubIncompatibility) > 1 ].
	conjunction := (isConclusion or: [ anRwPubGrubIncompatibility == root ])
		ifTrue: [ 'So,' ]
		ifFalse: [ 'And' ].
	description := anRwPubGrubIncompatibility description.
	first := anRwPubGrubIncompatibility causes first.
	second := anRwPubGrubIncompatibility causes last.
	(first isDerived and: [ second isDerived ])
		ifTrue: [ ^ self visit: anRwPubGrubIncompatibility derivedFrom: first and: second numbered: numbered conjunction: conjunction ].
	(first isDerived or: [ second isDerived ])
		ifTrue: [ 
			| derived external |
			derived := first isDerived ifTrue: [ first ] ifFalse: [ second ].
			external := first isDerived ifTrue: [ second ] ifFalse: [ first ].
			(lineNumbers at: derived ifAbsent: [ nil ])
				ifNotNil: [ :line | 
					^ self
						write: anRwPubGrubIncompatibility
						message: 'Because ' , (external andDescriptionWith: derived line: nil otherLine: line) , ', ' , description , '.'
						numbered: numbered ].
			(self isCollapsible: derived)
				ifTrue: [ 
					| collapsedDerived collapsedExternal |
					collapsedDerived := derived causes first isDerived ifTrue: [ derived causes first ] ifFalse: [ derived causes last ].
					collapsedExternal := derived causes first isDerived ifTrue: [ derived causes last ] ifFalse: [ derived causes first ].
					self visit: collapsedDerived conclusion: false.
					^ self
						write: anRwPubGrubIncompatibility
						message:
							conjunction , ' because ' , (collapsedExternal andDescriptionWith: external line: nil otherLine: nil) , ', ' , description , '.'
						numbered: numbered ].
			self visit: derived conclusion: false.
			^ self
				write: anRwPubGrubIncompatibility
				message: conjunction , ' because ' , external description , ', ' , description , '.'
				numbered: numbered ].
	self
		write: anRwPubGrubIncompatibility
		message: 'Because ' , (first andDescriptionWith: second line: nil otherLine: nil) , ', ' , description , '.'
		numbered: numbered

]

{ #category : 'private' }
RwPubGrubExplainer >> visit: anRwPubGrubIncompatibility derivedFrom: first and: second numbered: numbered conjunction: conjunction [
	"Write the lines explaining anRwPubGrubIncompatibility, derived from two derived incompatibilities"

	| description firstLine secondLine |
	description := anRwPubGrubIncompatibility description.
	firstLine := lineNumbers at: first ifAbsent: [ nil ].
	secondLine := lineNumbers at: second ifAbsent: [ nil ].
	(firstLine notNil and: [ secondLine notNil ])
		ifTrue: [ 
			^ self
				write: anRwPubGrubIncompatibility
				message: 'Because ' , (first andDescriptionWith: second line: firstLine otherLine: secondLine) , ', ' , description , '.'
				numbered: numbered ].
	(firstLine notNil or: [ secondLine notNil ])
		ifTrue: [ 
			| withLine withoutLine |
			withLine := firstLine ifNil: [ second ] ifNotNil: [ first ].
			withoutLine := firstLine ifNil: [ first ] ifNotNil: [ second ].
			self visit: withoutLine conclusion: false.
			^ self
				write: anRwPubGrubIncompatibility
				message:
					conjunction , ' because ' , withLine description , ' (' , (lineNumbers at: withLine) printString , '), ' , description , '.'
				numbered: numbered ].
	((self isSingleLine: first) or: [ self isSingleLine: second ])
		ifTrue: [ 
			| simple complex |
			simple := (self isSingleLine: second) ifTrue: [ second ] ifFalse: [ first ].
			complex := simple == second ifTrue: [ first ] ifFalse: [ second ].
			self visit: complex conclusion: false.
			self visit: simple conclusion: false.
			^ self write: anRwPubGrubIncompatibility message: 'Thus, ' , description , '.' numbered: numbered ].
	self visit: first conclusion: true.
	lines add: { ''. nil }.
	self visit: second conclusion: false.
	self
		write: anRwPubGrubIncompatibility
		message: conjunction , ' because ' , first description , ' (' , (lineNumbers at: first) printString , '), ' , description , '.'
		numbered: numbered

]

{ #category : 'private' }
RwPubGrubExplainer >> write: anRwPubGrubIncompatibility message: aString numbered: aBoolean [

	aBoolean
		ifTrue: [ 
			| number |
			number := lineNumbers size + 1.
			lineNumbers at: anRwPubGrubIncompatibility put: number.
			lines add: { aString. number } ]
		ifFalse: [ lines add: { aString. nil } ]

]

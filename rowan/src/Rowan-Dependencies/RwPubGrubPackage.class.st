"
A package the PubGrub solver (RwPubGrubSolver) reasons about: a dependency identity and its published versions, oldest first, each with the commit it names. The root package stands for the top-level project and has one version.

A set of the package's versions is an Integer used as a bit set, so that set operations are exact: bit i is the i-th published version, the next bit stands for every version that is not published, and the last for the package not being selected at all (see RwPubGrubTerm). Unpublished versions can never be chosen; they keep a requirement that no published version meets from being an empty set.
"
Class {
	#name : 'RwPubGrubPackage',
	#superclass : 'Object',
	#instVars : [
		'name',
		'versions',
		'isRoot'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubPackage class >> name: aString versions: anArray [
	"anArray holds, oldest first, two-element Arrays: an RwSemanticVersionNumber and the commit it names"

	^ self new
		setName: aString versions: anArray isRoot: false;
		yourself

]

{ #category : 'instance creation' }
RwPubGrubPackage class >> root [

	^ self new
		setName: 'the top-level project' versions: #( #(nil nil) ) isRoot: true;
		yourself

]

{ #category : 'accessing' }
RwPubGrubPackage >> allBits [
	"Every version, published or not, and the package not being selected"

	^ (1 bitShift: versions size + 2) - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> anyBits [
	"Every version, published or not"

	^ (1 bitShift: versions size + 1) - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> bitForVersionAt: anIndex [

	^ 1 bitShift: anIndex - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> bitsForRequirement: anRwVersionRequirement [
	"The published versions anRwVersionRequirement allows, and the unpublished ones when it allows any"

	| bits |
	bits := 0.
	versions
		doWithIndex: [ :each :index | 
			(anRwVersionRequirement allows: each first)
				ifTrue: [ bits := bits bitOr: (self bitForVersionAt: index) ] ].
	(anRwVersionRequirement isEmpty
		or: [ anRwVersionRequirement isExact and: [ versions anySatisfy: [ :each | each first = anRwVersionRequirement lower ] ] ])
		ifFalse: [ bits := bits bitOr: self unpublishedBit ].
	^ bits

]

{ #category : 'accessing' }
RwPubGrubPackage >> commitAt: anIndex [

	^ (versions at: anIndex) last

]

{ #category : 'printing' }
RwPubGrubPackage >> describeBits: anInteger [
	"Describe the published versions in anInteger, as runs of consecutive versions"

	| runs start stream |
	runs := OrderedCollection new.
	start := nil.
	1 to: versions size + 1 do: [ :index | 
		(index <= versions size and: [ self includesVersionAt: index in: anInteger ])
			ifTrue: [ start ifNil: [ start := index ] ]
			ifFalse: [ 
				start
					ifNotNil: [ 
						runs add: (self describeRunFrom: start to: index - 1).
						start := nil ] ] ].
	runs isEmpty
		ifTrue: [ ^ 'with no published version' ].
	stream := WriteStream on: String new.
	runs do: [ :each | stream nextPutAll: each ] separatedBy: [ stream nextPutAll: ' or ' ].
	^ stream contents

]

{ #category : 'printing' }
RwPubGrubPackage >> describeRunFrom: firstIndex to: lastIndex [

	firstIndex = lastIndex
		ifTrue: [ ^ (self versionAt: firstIndex) printString ].
	firstIndex = 1
		ifTrue: [ ^ '<= ' , (self versionAt: lastIndex) printString ].
	lastIndex = versions size
		ifTrue: [ ^ '>= ' , (self versionAt: firstIndex) printString ].
	^ '>= ' , (self versionAt: firstIndex) printString , ', <= ' , (self versionAt: lastIndex) printString

]

{ #category : 'testing' }
RwPubGrubPackage >> includesVersionAt: anIndex in: anInteger [

	^ (anInteger bitAnd: (self bitForVersionAt: anIndex)) ~= 0

]

{ #category : 'accessing' }
RwPubGrubPackage >> indicesIn: anInteger [
	"The indices of the published versions in anInteger, oldest first"

	^ (1 to: versions size) select: [ :index | self includesVersionAt: index in: anInteger ]

]

{ #category : 'testing' }
RwPubGrubPackage >> isRoot [

	^ isRoot

]

{ #category : 'accessing' }
RwPubGrubPackage >> name [

	^ name

]

{ #category : 'accessing' }
RwPubGrubPackage >> noneBit [
	"The package not being selected"

	^ 1 bitShift: versions size + 1

]

{ #category : 'printing' }
RwPubGrubPackage >> printOn: aStream [

	aStream nextPutAll: name

]

{ #category : 'private' }
RwPubGrubPackage >> setName: aString versions: anArray isRoot: aBoolean [

	name := aString.
	versions := anArray.
	isRoot := aBoolean

]

{ #category : 'accessing' }
RwPubGrubPackage >> unpublishedBit [
	"Every version that is not published"

	^ 1 bitShift: versions size

]

{ #category : 'accessing' }
RwPubGrubPackage >> versionAt: anIndex [

	^ (versions at: anIndex) first

]

{ #category : 'accessing' }
RwPubGrubPackage >> versions [

	^ versions

]

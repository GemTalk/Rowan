"
A package the PubGrub solver (RwPubGrubSolver) reasons about: a dependency identity and its published versions, oldest first, each with the commit it names. The root package stands for the top-level project and has one version.

A set of the package's versions is an Integer used as a bit set, so that set operations are exact (see RwPubGrubTerm). With n published versions, bits 1 to n are the published versions; the next n + 1 bits are the gaps of unpublished versions below the first, between each two, and above the last; and the last bit is the package not being selected at all.

Unpublished versions can never be chosen, so which gaps a set holds does not change which solutions there are. A requirement holds the gaps its range overlaps: so a requirement that no published version meets is not an empty set, which would make its negation always true, and two requirements that share no version do not overlap, which keeps explanations short. The versions of a package that depend on a dependency hold the gaps up to the next published version, as dart-lang/pub's ranges do.
"
Class {
	#name : 'RwPubGrubPackage',
	#superclass : 'Object',
	#instVars : [
		'name',
		'versions',
		'isRoot',
		'dependency',
		'declarer'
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

	^ (self noneBit bitShift: 1) - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> anyBits [
	"Every version, published or not"

	^ self noneBit - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> bitForGap: aGapIndex [
	"The unpublished versions below the first published version (0), between the published versions at aGapIndex and aGapIndex + 1, or above the last (the number of versions)"

	^ 1 bitShift: versions size + aGapIndex

]

{ #category : 'accessing' }
RwPubGrubPackage >> bitForVersionAt: anIndex [

	^ 1 bitShift: anIndex - 1

]

{ #category : 'accessing' }
RwPubGrubPackage >> bitsForRequirement: anRwVersionRequirement [
	"The published versions anRwVersionRequirement allows, and the gaps of unpublished versions its range overlaps"

	| bits |
	bits := 0.
	versions
		doWithIndex: [ :each :index | 
			(anRwVersionRequirement allows: each first)
				ifTrue: [ bits := bits bitOr: (self bitForVersionAt: index) ] ].
	anRwVersionRequirement isEmpty
		ifTrue: [ ^ bits ].
	0 to: versions size do: [ :gap | 
		(self requirement: anRwVersionRequirement overlapsGap: gap)
			ifTrue: [ bits := bits bitOr: (self bitForGap: gap) ] ].
	^ bits

]

{ #category : 'accessing' }
RwPubGrubPackage >> commitAt: anIndex [

	^ (versions at: anIndex) last

]

{ #category : 'accessing' }
RwPubGrubPackage >> declarer [
	"The identity of the dependency that first declared the receiver's dependency, nil for the top-level project"

	^ declarer

]

{ #category : 'accessing' }
RwPubGrubPackage >> dependency [
	"The first RwProjectDependency met for the receiver's identity, which says where its versions come from"

	^ dependency

]

{ #category : 'accessing' }
RwPubGrubPackage >> dependency: anRwProjectDependency declarer: declarerOrNil [

	dependency := anRwProjectDependency.
	declarer := declarerOrNil

]

{ #category : 'accessing' }
RwPubGrubPackage >> dependerBitsFrom: firstIndex to: lastIndex [
	"The published versions from firstIndex to lastIndex, which have the same dependency, and the unpublished versions up to the next published version; with those below when firstIndex is the first"

	| bits |
	bits := 0.
	firstIndex to: lastIndex do: [ :index | 
		bits := (bits bitOr: (self bitForVersionAt: index)) bitOr: (self bitForGap: index) ].
	firstIndex = 1
		ifTrue: [ bits := bits bitOr: (self bitForGap: 0) ].
	^ bits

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

	^ 1 bitShift: versions size * 2 + 1

]

{ #category : 'printing' }
RwPubGrubPackage >> printOn: aStream [

	aStream nextPutAll: name

]

{ #category : 'private' }
RwPubGrubPackage >> requirement: anRwVersionRequirement overlapsGap: aGapIndex [
	"True when the range of anRwVersionRequirement (not empty) overlaps the versions strictly between the published versions around aGapIndex"

	| below above lower upper |
	below := aGapIndex = 0
		ifTrue: [ nil ]
		ifFalse: [ self versionAt: aGapIndex ].
	above := aGapIndex = versions size
		ifTrue: [ nil ]
		ifFalse: [ self versionAt: aGapIndex + 1 ].
	lower := anRwVersionRequirement lower.
	upper := anRwVersionRequirement upper.
	(lower isNil or: [ above isNil or: [ lower < above ] ])
		ifFalse: [ ^ false ].
	anRwVersionRequirement isExact
		ifTrue: [ ^ below isNil or: [ below < lower ] ].
	^ upper isNil or: [ below isNil or: [ below < upper ] ]

]

{ #category : 'private' }
RwPubGrubPackage >> setName: aString versions: anArray isRoot: aBoolean [

	name := aString.
	versions := anArray.
	isRoot := aBoolean

]

{ #category : 'accessing' }
RwPubGrubPackage >> versionAt: anIndex [

	^ (versions at: anIndex) first

]

{ #category : 'accessing' }
RwPubGrubPackage >> versions [

	^ versions

]

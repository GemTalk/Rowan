"
An incompatibility of the PubGrub solver (RwPubGrubSolver): a set of terms (RwPubGrubTerm), at most one per package, that are not all true in any solution.

Its kind says why. A #dependency incompatibility, {foo S, not bar R}, says that versions S of foo depend on bar R; the depender may be the root package, standing for the top-level project or, when dependerLabel names one, for a dependency the top-level project pins by #branch, #commit or #localPath. A #noVersions incompatibility, {foo S}, says that no published version of foo is in S. A #derived incompatibility was derived during conflict resolution from its two causes; the derivation graph of the incompatibility that proves solving failed is what RwPubGrubExplainer explains.

The descriptions follow those of dart-lang/pub (lib/src/solver/incompatibility.dart).
"
Class {
	#name : 'RwPubGrubIncompatibility',
	#superclass : 'Object',
	#instVars : [
		'terms',
		'kind',
		'causes',
		'dependerLabel'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubIncompatibility class >> dependencyOf: dependerTerm on: dependeeTerm dependerLabel: aStringOrNil [
	"dependerTerm's versions depend on dependeeTerm (a positive term)"

	^ self new
		setTerms: { dependerTerm. (dependeeTerm negate) } kind: #dependency causes: nil dependerLabel: aStringOrNil;
		yourself

]

{ #category : 'instance creation' }
RwPubGrubIncompatibility class >> noVersions: anRwPubGrubTerm [

	^ self new
		setTerms: { anRwPubGrubTerm } kind: #noVersions causes: nil dependerLabel: nil;
		yourself

]

{ #category : 'instance creation' }
RwPubGrubIncompatibility class >> terms: aCollection causes: anArray [
	"A derived incompatibility. Terms on the same package are intersected, and a positive root term is dropped when there are others, since it is always satisfied."

	| merged |
	merged := OrderedCollection new.
	aCollection
		do: [ :term | 
			| index |
			index := merged findFirst: [ :each | each package == term package ].
			index = 0
				ifTrue: [ merged add: term ]
				ifFalse: [ merged at: index put: ((merged at: index) intersect: term) ] ].
	(merged size > 1 and: [ merged anySatisfy: [ :each | each package isRoot and: [ each isPositive ] ] ])
		ifTrue: [ merged := merged reject: [ :each | each package isRoot and: [ each isPositive ] ] ].
	^ self new
		setTerms: merged asArray kind: #derived causes: anArray dependerLabel: nil;
		yourself

]

{ #category : 'printing' }
RwPubGrubIncompatibility >> andDescriptionWith: anRwPubGrubIncompatibility line: thisLineOrNil otherLine: otherLineOrNil [
	"Describe the receiver and anRwPubGrubIncompatibility together, as briefly as they allow"

	(self requiresBothDescriptionWith: anRwPubGrubIncompatibility line: thisLineOrNil otherLine: otherLineOrNil)
		ifNotNil: [ :description | ^ description ].
	(self requiresThroughDescriptionWith: anRwPubGrubIncompatibility line: thisLineOrNil otherLine: otherLineOrNil)
		ifNotNil: [ :description | ^ description ].
	(self requiresForbiddenDescriptionWith: anRwPubGrubIncompatibility line: thisLineOrNil otherLine: otherLineOrNil)
		ifNotNil: [ :description | ^ description ].
	^ self description , (self lineSuffix: thisLineOrNil) , ' and ' , anRwPubGrubIncompatibility description
		, (self lineSuffix: otherLineOrNil)

]

{ #category : 'accessing' }
RwPubGrubIncompatibility >> causes [
	"The two incompatibilities a derived incompatibility was derived from, else nil"

	^ causes

]

{ #category : 'accessing' }
RwPubGrubIncompatibility >> dependerLabel [

	^ dependerLabel

]

{ #category : 'printing' }
RwPubGrubIncompatibility >> description [

	| positives negatives |
	kind == #dependency
		ifTrue: [ ^ (self terse: terms first allowEvery: true) , ' depends on ' , (self terse: terms last allowEvery: false) ].
	kind == #noVersions
		ifTrue: [ 
			^ (terms first label isNil and: [ terms first isAny ])
				ifTrue: [ terms first package name , ' has no published versions' ]
				ifFalse: [ 'no published version of ' , terms first package name , ' matches ' , terms first versionsDescription ] ].
	self isFailure
		ifTrue: [ ^ 'the dependencies cannot be resolved' ].
	terms size = 1
		ifTrue: [ 
			^ (self terse: terms first allowEvery: false) , ' is '
				, (terms first isPositive ifTrue: [ 'forbidden' ] ifFalse: [ 'required' ]) ].
	(terms size = 2 and: [ terms first isPositive = terms last isPositive ])
		ifTrue: [ 
			^ terms first isPositive
				ifTrue: [ (self terse: terms first allowEvery: false) , ' is incompatible with ' , (self terse: terms last allowEvery: false) ]
				ifFalse: [ 'either ' , (self terse: terms first allowEvery: false) , ' or ' , (self terse: terms last allowEvery: false) ] ].
	positives := terms select: [ :each | each isPositive ].
	negatives := terms reject: [ :each | each isPositive ].
	(positives notEmpty and: [ negatives notEmpty ])
		ifTrue: [ 
			^ positives size = 1
				ifTrue: [ (self terse: positives first allowEvery: true) , ' requires ' , (self join: negatives with: ' or ') ]
				ifFalse: [ 'if ' , (self join: positives with: ' and ') , ' then ' , (self join: negatives with: ' or ') ] ].
	^ positives notEmpty
		ifTrue: [ 'one of ' , (self join: positives with: ' or ') , ' must be false' ]
		ifFalse: [ 'one of ' , (self join: negatives with: ' or ') , ' must be true' ]

]

{ #category : 'testing' }
RwPubGrubIncompatibility >> isDependency [

	^ kind == #dependency

]

{ #category : 'testing' }
RwPubGrubIncompatibility >> isDerived [

	^ kind == #derived

]

{ #category : 'testing' }
RwPubGrubIncompatibility >> isFailure [
	"True when the receiver says that the root package cannot be selected, so there is no solution"

	^ terms isEmpty or: [ terms size = 1 and: [ terms first package isRoot ] ]

]

{ #category : 'testing' }
RwPubGrubIncompatibility >> isNoVersions [

	^ kind == #noVersions

]

{ #category : 'private' }
RwPubGrubIncompatibility >> join: aCollectionOfTerms with: aString [

	| stream |
	stream := WriteStream on: String new.
	aCollectionOfTerms do: [ :each | stream nextPutAll: (self terse: each allowEvery: false) ] separatedBy: [ stream nextPutAll: aString ].
	^ stream contents

]

{ #category : 'private' }
RwPubGrubIncompatibility >> lineSuffix: aLineNumberOrNil [

	^ aLineNumberOrNil
		ifNil: [ '' ]
		ifNotNil: [ ' (' , aLineNumberOrNil printString , ')' ]

]

{ #category : 'printing' }
RwPubGrubIncompatibility >> printOn: aStream [

	aStream nextPutAll: self description

]

{ #category : 'private' }
RwPubGrubIncompatibility >> requiresBothDescriptionWith: other line: thisLine otherLine: otherLine [
	"foo depends on both bar R (thisLine) and baz T (otherLine), or nil"

	| thisPositive otherPositive |
	(terms size = 1 or: [ other terms size = 1 ])
		ifTrue: [ ^ nil ].
	thisPositive := self singleTermWhere: [ :each | each isPositive ].
	otherPositive := other singleTermWhere: [ :each | each isPositive ].
	(thisPositive isNil or: [ otherPositive isNil ])
		ifTrue: [ ^ nil ].
	(thisPositive package == otherPositive package and: [ dependerLabel = other dependerLabel ])
		ifFalse: [ ^ nil ].
	^ (self terse: thisPositive allowEvery: true)
		, ((self isDependency and: [ other isDependency ]) ifTrue: [ ' depends on both ' ] ifFalse: [ ' requires both ' ])
		, (self join: (terms reject: [ :each | each isPositive ]) with: ' or ') , (self lineSuffix: thisLine) , ' and '
		, (other join: (other terms reject: [ :each | each isPositive ]) with: ' or ') , (self lineSuffix: otherLine)

]

{ #category : 'private' }
RwPubGrubIncompatibility >> requiresForbiddenDescriptionWith: other line: thisLine otherLine: otherLine [
	"foo depends on bar R which is forbidden, when one of the two has a single term that the other's negative term requires; or nil"

	| prior latter priorLine latterLine negative positives stream |
	(terms size ~= 1 and: [ other terms size ~= 1 ])
		ifTrue: [ ^ nil ].
	terms size = 1
		ifTrue: [ 
			prior := other.
			latter := self.
			priorLine := otherLine.
			latterLine := thisLine ]
		ifFalse: [ 
			prior := self.
			latter := other.
			priorLine := thisLine.
			latterLine := otherLine ].
	negative := prior singleTermWhere: [ :each | each isPositive not ].
	negative ifNil: [ ^ nil ].
	(latter terms first isPositive and: [ negative negate satisfies: latter terms first ])
		ifFalse: [ ^ nil ].
	positives := prior terms select: [ :each | each isPositive ].
	positives isEmpty
		ifTrue: [ ^ nil ].
	stream := WriteStream on: String new.
	positives size > 1
		ifTrue: [ stream nextPutAll: 'if ' , (prior join: positives with: ' or ') , ' then ' ]
		ifFalse: [ 
			stream
				nextPutAll: (prior terse: positives first allowEvery: true);
				nextPutAll: (prior isDependency ifTrue: [ ' depends on ' ] ifFalse: [ ' requires ' ]) ].
	stream
		nextPutAll: (latter terse: latter terms first allowEvery: false);
		nextPutAll: ' '.
	priorLine ifNotNil: [ stream nextPutAll: '(' , priorLine printString , ') ' ].
	stream nextPutAll: (latter isNoVersions ifTrue: [ 'which matches no published version' ] ifFalse: [ 'which is forbidden' ]).
	stream nextPutAll: (self lineSuffix: latterLine).
	^ stream contents

]

{ #category : 'private' }
RwPubGrubIncompatibility >> requiresThroughDescriptionWith: other line: thisLine otherLine: otherLine [
	"foo depends on bar R which depends on baz T, when the first's negative term is the other's positive one; or nil"

	| thisNegative otherNegative thisPositive otherPositive prior priorNegative priorLine latter latterLine priorPositives stream |
	(terms size = 1 or: [ other terms size = 1 ])
		ifTrue: [ ^ nil ].
	thisNegative := self singleTermWhere: [ :each | each isPositive not ].
	otherNegative := other singleTermWhere: [ :each | each isPositive not ].
	(thisNegative isNil and: [ otherNegative isNil ])
		ifTrue: [ ^ nil ].
	thisPositive := self singleTermWhere: [ :each | each isPositive ].
	otherPositive := other singleTermWhere: [ :each | each isPositive ].
	(thisNegative notNil
		and: [ otherPositive notNil and: [ thisNegative package == otherPositive package and: [ thisNegative negate satisfies: otherPositive ] ] ])
		ifTrue: [ 
			prior := self.
			priorNegative := thisNegative.
			priorLine := thisLine.
			latter := other.
			latterLine := otherLine ]
		ifFalse: [ 
			(otherNegative notNil
				and: [ thisPositive notNil and: [ otherNegative package == thisPositive package and: [ otherNegative negate satisfies: thisPositive ] ] ])
				ifFalse: [ ^ nil ].
			prior := other.
			priorNegative := otherNegative.
			priorLine := otherLine.
			latter := self.
			latterLine := thisLine ].
	priorPositives := prior terms select: [ :each | each isPositive ].
	stream := WriteStream on: String new.
	priorPositives size > 1
		ifTrue: [ stream nextPutAll: 'if ' , (prior join: priorPositives with: ' or ') , ' then ' ]
		ifFalse: [ 
			stream
				nextPutAll: (prior terse: priorPositives first allowEvery: true);
				nextPutAll: (prior isDependency ifTrue: [ ' depends on ' ] ifFalse: [ ' requires ' ]) ].
	stream
		nextPutAll: (prior terse: priorNegative allowEvery: false);
		nextPutAll: (self lineSuffix: priorLine);
		nextPutAll: (latter isDependency ifTrue: [ ' which depends on ' ] ifFalse: [ ' which requires ' ]);
		nextPutAll: (latter join: (latter terms reject: [ :each | each isPositive ]) with: ' or ');
		nextPutAll: (self lineSuffix: latterLine).
	^ stream contents

]

{ #category : 'private' }
RwPubGrubIncompatibility >> setTerms: anArray kind: aSymbol causes: anArrayOrNil dependerLabel: aStringOrNil [

	terms := anArray.
	kind := aSymbol.
	causes := anArrayOrNil.
	dependerLabel := aStringOrNil

]

{ #category : 'private' }
RwPubGrubIncompatibility >> singleTermWhere: aBlock [
	"The one term for which aBlock is true, else nil"

	| found |
	found := nil.
	terms
		do: [ :each | 
			(aBlock value: each)
				ifTrue: [ 
					found ifNotNil: [ ^ nil ].
					found := each ] ].
	^ found

]

{ #category : 'accessing' }
RwPubGrubIncompatibility >> terms [

	^ terms

]

{ #category : 'private' }
RwPubGrubIncompatibility >> terse: anRwPubGrubTerm allowEvery: aBoolean [
	"Describe anRwPubGrubTerm's versions; the root package is the top-level project, or the dependency named by dependerLabel"

	anRwPubGrubTerm package isRoot
		ifTrue: [ ^ dependerLabel ifNil: [ anRwPubGrubTerm package name ] ].
	(aBoolean not and: [ anRwPubGrubTerm label isNil and: [ anRwPubGrubTerm isAny ] ])
		ifTrue: [ ^ anRwPubGrubTerm package name ].
	^ anRwPubGrubTerm description

]

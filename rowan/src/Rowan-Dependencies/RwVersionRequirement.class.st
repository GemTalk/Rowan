"
A range of semantic versions that a project dependency accepts. A requirement is a lower bound (inclusive) and an upper bound (exclusive, or inclusive for an exact version), either of which may be absent.

Built from a dependency spec with one of #from (this version up to, not including, the next major), #upToNextMinor (up to, not including, the next minor), #exact, or #range (an array of lower and upper bound, the upper bound excluded).

A pre-release version is only allowed when the lower bound is a pre-release of the same normal version, so a requirement does not pick up pre-releases unless asked. Intersecting keeps only the opt-ins both requirements have, so that (a intersect: b) allows: v is exactly (a allows: v) and (b allows: v).
"
Class {
	#name : 'RwVersionRequirement',
	#superclass : 'Object',
	#instVars : [
		'lower',
		'upper',
		'upperInclusive',
		'preReleaseOptIns'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwVersionRequirement class >> exact: aVersion [

	^ self new
		setLower: aVersion upper: aVersion upperInclusive: true;
		yourself

]

{ #category : 'instance creation' }
RwVersionRequirement class >> from: aVersion [
	"Allow aVersion up to, not including, the next major version"

	^ self new
		setLower: aVersion upper: (self versionWithMajor: aVersion normalVersion first + 1 minor: 0) upperInclusive: false;
		yourself

]

{ #category : 'instance creation' }
RwVersionRequirement class >> fromDependencySpec: aDictionary [
	"Answer the requirement named by #from, #upToNextMinor, #exact or #range, nil if none is present. Signal an Error if more than one is."

	| keys key value |
	keys := #(#from #upToNextMinor #exact #range)
		select: [ :each | (self valueIn: aDictionary at: each) notNil ].
	keys isEmpty
		ifTrue: [ ^ nil ].
	keys size > 1
		ifTrue: [ self error: 'A dependency may give only one of #from, #upToNextMinor, #exact and #range, not ' , keys printString ].
	key := keys first.
	value := self valueIn: aDictionary at: key.
	key == #range
		ifTrue: [ 
			(value isKindOf: SequenceableCollection)
				ifFalse: [ self error: '#range must be an array of a lower and an upper version' ].
			value size = 2
				ifFalse: [ self error: '#range must be an array of a lower and an upper version' ].
			^ self new
				setLower: (self versionFromString: value first) upper: (self versionFromString: value last) upperInclusive: false;
				yourself ].
	^ self perform: (key , ':') asSymbol with: (self versionFromString: value)

]

{ #category : 'instance creation' }
RwVersionRequirement class >> upToNextMinor: aVersion [
	"Allow aVersion up to, not including, the next minor version"

	^ self new
		setLower: aVersion
			upper: (self versionWithMajor: aVersion normalVersion first minor: (aVersion normalVersion at: 2) + 1)
			upperInclusive: false;
		yourself

]

{ #category : 'private' }
RwVersionRequirement class >> valueIn: aDictionary at: aKey [

	^ aDictionary at: aKey ifAbsent: [ aDictionary at: aKey asString ifAbsent: [ nil ] ]

]

{ #category : 'instance creation' }
RwVersionRequirement class >> versionFromString: aString [

	^ RwSemanticVersionNumber fromString: aString

]

{ #category : 'instance creation' }
RwVersionRequirement class >> versionFromTag: aString [
	"Answer the semantic version a git tag names, or nil. One leading $v is allowed; the rest must be major.minor.patch[-prerelease][+build]."

	| string |
	(aString isKindOf: String)
		ifFalse: [ ^ nil ].
	string := (aString notEmpty and: [ aString first = $v ])
		ifTrue: [ aString copyFrom: 2 to: aString size ]
		ifFalse: [ aString ].
	string isEmpty
		ifTrue: [ ^ nil ].
	^ [ 
	| version |
	version := RwSemanticVersionNumber fromString: string.
	version printString = string
		ifTrue: [ version ]
		ifFalse: [ nil ] ] on: Error do: [ :ex | ex return: nil ]

]

{ #category : 'private' }
RwVersionRequirement class >> versionWithMajor: major minor: minor [

	^ RwSemanticVersionNumber fromString: major printString , '.' , minor printString , '.0'

]

{ #category : 'testing' }
RwVersionRequirement >> allows: aVersion [

	(self isWithinBounds: aVersion)
		ifFalse: [ ^ false ].
	aVersion preReleaseVersion isEmpty
		ifTrue: [ ^ true ].
	^ preReleaseOptIns anySatisfy: [ :each | each = aVersion normalVersion ]

]

{ #category : 'operations' }
RwVersionRequirement >> intersect: aRequirement [
	"Answer the requirement that allows what both the receiver and aRequirement allow; it isEmpty when there is none."

	| newLower newUpper newInclusive |
	newLower := self laterOf: lower and: aRequirement lower.
	newUpper := upper.
	newInclusive := upperInclusive.
	aRequirement upper
		ifNotNil: [ :other | 
			(newUpper isNil or: [ other < newUpper or: [ other = newUpper and: [ aRequirement upperInclusive not ] ] ])
				ifTrue: [ 
					newUpper := other.
					newInclusive := aRequirement upperInclusive ] ].
	^ self class new
		setLower: newLower
			upper: newUpper
			upperInclusive: newInclusive
			preReleaseOptIns: (preReleaseOptIns select: [ :each | aRequirement preReleaseOptIns includes: each ]);
		yourself

]

{ #category : 'testing' }
RwVersionRequirement >> isEmpty [

	(lower isNil or: [ upper isNil ])
		ifTrue: [ ^ false ].
	lower < upper
		ifTrue: [ ^ false ].
	^ (lower = upper and: [ upperInclusive ]) not

]

{ #category : 'testing' }
RwVersionRequirement >> isExact [
	"True when the receiver allows exactly one version (the lower bound is always inclusive)"

	^ lower notNil and: [ lower = upper and: [ upperInclusive ] ]

]

{ #category : 'private' }
RwVersionRequirement >> isWithinBounds: aVersion [

	(lower notNil and: [ aVersion < lower ])
		ifTrue: [ ^ false ].
	upper isNil
		ifTrue: [ ^ true ].
	^ upperInclusive
		ifTrue: [ aVersion < upper or: [ aVersion = upper ] ]
		ifFalse: [ aVersion < upper ]

]

{ #category : 'private' }
RwVersionRequirement >> laterOf: aVersion and: anotherVersion [

	aVersion isNil
		ifTrue: [ ^ anotherVersion ].
	anotherVersion isNil
		ifTrue: [ ^ aVersion ].
	^ aVersion < anotherVersion
		ifTrue: [ anotherVersion ]
		ifFalse: [ aVersion ]

]

{ #category : 'accessing' }
RwVersionRequirement >> lower [

	^ lower

]

{ #category : 'accessing' }
RwVersionRequirement >> preReleaseOptIns [
	"The normal versions (major.minor.patch) whose pre-releases the receiver allows"

	^ preReleaseOptIns

]

{ #category : 'printing' }
RwVersionRequirement >> printOn: aStream [

	self isEmpty
		ifTrue: [ ^ aStream nextPutAll: 'empty' ].
	(lower notNil and: [ upper notNil and: [ lower = upper ] ])
		ifTrue: [ ^ aStream nextPutAll: '= ' , lower printString ].
	lower ifNotNil: [ aStream nextPutAll: '>= ' , lower printString ].
	upper
		ifNotNil: [ 
			lower ifNotNil: [ aStream nextPutAll: ', ' ].
			aStream nextPutAll: (upperInclusive ifTrue: [ '<= ' ] ifFalse: [ '< ' ]) , upper printString ]

]

{ #category : 'private' }
RwVersionRequirement >> setLower: aLowerVersion upper: anUpperVersion upperInclusive: aBoolean [

	self
		setLower: aLowerVersion
		upper: anUpperVersion
		upperInclusive: aBoolean
		preReleaseOptIns: ((aLowerVersion notNil and: [ aLowerVersion preReleaseVersion notEmpty ])
			ifTrue: [ { aLowerVersion normalVersion } ]
			ifFalse: [ #() ])

]

{ #category : 'private' }
RwVersionRequirement >> setLower: aLowerVersion upper: anUpperVersion upperInclusive: aBoolean preReleaseOptIns: aCollection [

	lower := aLowerVersion.
	upper := anUpperVersion.
	upperInclusive := aBoolean.
	preReleaseOptIns := aCollection

]

{ #category : 'accessing' }
RwVersionRequirement >> upper [

	^ upper

]

{ #category : 'accessing' }
RwVersionRequirement >> upperInclusive [

	^ upperInclusive

]

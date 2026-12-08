"
A term of the PubGrub solver (RwPubGrubSolver): a statement about one package (an RwPubGrubPackage). A positive term, foo S, says that a version in the set S of foo is selected. A negative term, not foo S, says that foo is not selected at a version in S, which is also true when foo is not selected at all.

The term is held as the set of outcomes it allows, a bit set over the package's versions (see RwPubGrubPackage), so intersection, union, difference and negation are exact. A label, the printString of the requirement the term was made from, is kept while the term's set of versions is unchanged, for explanations.
"
Class {
	#name : 'RwPubGrubTerm',
	#superclass : 'Object',
	#instVars : [
		'package',
		'bits',
		'label'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubTerm class >> package: anRwPubGrubPackage bits: anInteger label: aStringOrNil [

	^ self new
		setPackage: anRwPubGrubPackage bits: anInteger label: aStringOrNil;
		yourself

]

{ #category : 'instance creation' }
RwPubGrubTerm class >> package: anRwPubGrubPackage requirement: anRwVersionRequirement [
	"The positive term for the versions anRwVersionRequirement allows"

	^ self
		package: anRwPubGrubPackage
		bits: (anRwPubGrubPackage bitsForRequirement: anRwVersionRequirement)
		label: anRwVersionRequirement printString

]

{ #category : 'accessing' }
RwPubGrubTerm >> allowedVersions [
	"The published versions the receiver allows, oldest first"

	^ (package indicesIn: bits) collect: [ :index | package versionAt: index ]

]

{ #category : 'accessing' }
RwPubGrubTerm >> bits [

	^ bits

]

{ #category : 'printing' }
RwPubGrubTerm >> description [
	"Describe the receiver's versions as a positive term, foo S: by its requirement while it has one"

	package isRoot
		ifTrue: [ ^ package name ].
	(label isNil and: [ self isAny ])
		ifTrue: [ ^ 'every version of ' , package name ].
	^ package name , ' ' , self versionsDescription

]

{ #category : 'operations' }
RwPubGrubTerm >> difference: anRwPubGrubTerm [

	^ self withBits: (bits bitAnd: (anRwPubGrubTerm bits bitXor: package allBits)) from: anRwPubGrubTerm

]

{ #category : 'operations' }
RwPubGrubTerm >> intersect: anRwPubGrubTerm [

	^ self withBits: (bits bitAnd: anRwPubGrubTerm bits) from: anRwPubGrubTerm

]

{ #category : 'testing' }
RwPubGrubTerm >> isAny [
	"True when the receiver names every version of its package, published or not"

	^ (self versionBits bitAnd: package anyBits) = package anyBits

]

{ #category : 'testing' }
RwPubGrubTerm >> isDisjointFrom: anRwPubGrubTerm [

	^ (bits bitAnd: anRwPubGrubTerm bits) = 0

]

{ #category : 'testing' }
RwPubGrubTerm >> isEmpty [

	^ bits = 0

]

{ #category : 'testing' }
RwPubGrubTerm >> isPositive [

	^ (bits bitAnd: package noneBit) = 0

]

{ #category : 'accessing' }
RwPubGrubTerm >> label [

	^ label

]

{ #category : 'operations' }
RwPubGrubTerm >> negate [

	^ self class package: package bits: (bits bitXor: package allBits) label: label

]

{ #category : 'accessing' }
RwPubGrubTerm >> package [

	^ package

]

{ #category : 'printing' }
RwPubGrubTerm >> printOn: aStream [

	self isPositive
		ifFalse: [ aStream nextPutAll: 'not ' ].
	aStream nextPutAll: self description

]

{ #category : 'testing' }
RwPubGrubTerm >> satisfies: anRwPubGrubTerm [
	"True when every outcome the receiver allows, anRwPubGrubTerm allows"

	^ (bits bitAnd: anRwPubGrubTerm bits) = bits

]

{ #category : 'private' }
RwPubGrubTerm >> setPackage: anRwPubGrubPackage bits: anInteger label: aStringOrNil [

	package := anRwPubGrubPackage.
	bits := anInteger.
	label := aStringOrNil

]

{ #category : 'operations' }
RwPubGrubTerm >> union: anRwPubGrubTerm [

	^ self withBits: (bits bitOr: anRwPubGrubTerm bits) from: anRwPubGrubTerm

]

{ #category : 'accessing' }
RwPubGrubTerm >> versionBits [
	"The versions the receiver names: those it allows if positive, those it excludes if negative"

	^ self isPositive
		ifTrue: [ bits ]
		ifFalse: [ bits bitXor: package allBits ]

]

{ #category : 'printing' }
RwPubGrubTerm >> versionsDescription [
	"Describe the versions the receiver names: by its requirement's printString while it has one, else by its published versions"

	^ label ifNil: [ package describeBits: self versionBits ]

]

{ #category : 'private' }
RwPubGrubTerm >> withBits: anInteger from: anRwPubGrubTerm [
	"A term on the same package allowing anInteger, keeping the label of whichever operand names the same versions"

	| term |
	term := self class package: package bits: anInteger label: nil.
	{ self. anRwPubGrubTerm }
		do: [ :each | 
			(each label notNil and: [ each versionBits = term versionBits ])
				ifTrue: [ ^ self class package: package bits: anInteger label: each label ] ].
	^ term

]

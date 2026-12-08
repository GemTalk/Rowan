"
The partial solution of the PubGrub solver (RwPubGrubSolver): the assignments (RwPubGrubAssignment) made so far, in order, and the version decided for each package that has a decision. The decision level is the number of decisions; the root package's decision is level 1.

For each package it keeps the intersection of its assignments, against which a term is satisfied (every outcome the assignments allow, the term allows), contradicted (none is), or neither.
"
Class {
	#name : 'RwPubGrubPartialSolution',
	#superclass : 'Object',
	#instVars : [
		'assignments',
		'decisions',
		'terms'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubPartialSolution class >> new [

	^ self basicNew initialize

]

{ #category : 'private' }
RwPubGrubPartialSolution >> assign: anRwPubGrubTerm cause: anIncompatibilityOrNil [

	| package |
	assignments
		add:
			(RwPubGrubAssignment
				term: anRwPubGrubTerm
				decisionLevel: self decisionLevel
				cause: anIncompatibilityOrNil
				index: assignments size + 1).
	package := anRwPubGrubTerm package.
	terms
		at: package
		put: ((terms at: package ifAbsent: [ nil ]) ifNil: [ anRwPubGrubTerm ] ifNotNil: [ :term | term intersect: anRwPubGrubTerm ])

]

{ #category : 'solving' }
RwPubGrubPartialSolution >> backtrack: aDecisionLevel [
	"Remove the assignments made after aDecisionLevel"

	[ assignments last decisionLevel > aDecisionLevel ]
		whileTrue: [ 
			| removed |
			removed := assignments removeLast.
			removed isDecision
				ifTrue: [ decisions removeKey: removed term package ] ].
	terms := IdentityDictionary new.
	assignments
		do: [ :each | 
			| package |
			package := each term package.
			terms
				at: package
				put: ((terms at: package ifAbsent: [ nil ]) ifNil: [ each term ] ifNotNil: [ :term | term intersect: each term ]) ]

]

{ #category : 'solving' }
RwPubGrubPartialSolution >> decide: anRwPubGrubPackage versionAt: anIndex [

	decisions at: anRwPubGrubPackage put: anIndex.
	self
		assign: (RwPubGrubTerm package: anRwPubGrubPackage bits: (anRwPubGrubPackage bitForVersionAt: anIndex) label: nil)
		cause: nil

]

{ #category : 'accessing' }
RwPubGrubPartialSolution >> decisionLevel [

	^ decisions size

]

{ #category : 'accessing' }
RwPubGrubPartialSolution >> decisions [
	"Pairs of a package and the index of the version decided for it, in the order decided"

	^ (assignments select: [ :each | each isDecision ]) collect: [ :each | { each term package. decisions at: each term package } ]

]

{ #category : 'solving' }
RwPubGrubPartialSolution >> derive: anRwPubGrubTerm cause: anRwPubGrubIncompatibility [

	self assign: anRwPubGrubTerm cause: anRwPubGrubIncompatibility

]

{ #category : 'initialization' }
RwPubGrubPartialSolution >> initialize [

	assignments := OrderedCollection new.
	decisions := IdentityDictionary new.
	terms := IdentityDictionary new

]

{ #category : 'testing' }
RwPubGrubPartialSolution >> relationTo: anRwPubGrubTerm [
	"Answer #satisfies, #contradicts or #inconclusive"

	| term |
	term := terms at: anRwPubGrubTerm package ifAbsent: [ ^ #inconclusive ].
	(term satisfies: anRwPubGrubTerm)
		ifTrue: [ ^ #satisfies ].
	(term isDisjointFrom: anRwPubGrubTerm)
		ifTrue: [ ^ #contradicts ].
	^ #inconclusive

]

{ #category : 'solving' }
RwPubGrubPartialSolution >> satisfier: anRwPubGrubTerm [
	"Answer the earliest assignment such that the assignments up to and including it satisfy anRwPubGrubTerm"

	| term |
	term := nil.
	assignments
		do: [ :each | 
			each term package == anRwPubGrubTerm package
				ifTrue: [ 
					term := term ifNil: [ each term ] ifNotNil: [ term intersect: each term ].
					(term satisfies: anRwPubGrubTerm)
						ifTrue: [ ^ each ] ] ].
	^ self error: 'The partial solution does not satisfy ' , anRwPubGrubTerm printString

]

{ #category : 'testing' }
RwPubGrubPartialSolution >> satisfies: anRwPubGrubTerm [

	^ (self relationTo: anRwPubGrubTerm) == #satisfies

]

{ #category : 'accessing' }
RwPubGrubPartialSolution >> termFor: anRwPubGrubPackage [

	^ terms at: anRwPubGrubPackage ifAbsent: [ nil ]

]

{ #category : 'accessing' }
RwPubGrubPartialSolution >> undecidedPackages [
	"The packages that must be selected and have no decision yet, in the order they were first assigned"

	| result |
	result := OrderedCollection new.
	assignments
		do: [ :each | 
			| package |
			package := each term package.
			((result includes: package) not
				and: [ (decisions includesKey: package) not and: [ (terms at: package) isPositive ] ])
				ifTrue: [ result add: package ] ].
	^ result

]

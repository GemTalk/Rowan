"
Chooses a version of each dependency by PubGrub, Natalie Weizenbaum's algorithm (dart-lang/pub doc/solver.md), as Dart's pub, Bundler and SwiftPM do. It prefers the newest version a package's requirements allow, or the version its provider prefers (a previous pin) while that one is allowed.

The pieces are as in the description:
- terms (RwPubGrubTerm) are sets of a package's (RwPubGrubPackage) versions;
- incompatibilities (RwPubGrubIncompatibility) are sets of terms that cannot all be true: dependencies, no published versions, or derived;
- the partial solution (RwPubGrubPartialSolution) holds the decisions and derivations (RwPubGrubAssignment) made so far.
The solver alternates unit propagation, which derives what the incompatibilities force, with decision making, which picks a version of a package that must be selected and adds its dependencies as incompatibilities. When an incompatibility is satisfied it resolves the conflict, deriving the root cause and backjumping. When it derives that the root package cannot be selected, it signals an RwDependencyConflict whose explanation (see RwPubGrubExplainer) is the derivation.

Where pub's terms are version ranges, here they are sets of a package's published versions and the gaps between them (see RwPubGrubPackage), so every set operation is exact. As in pub, a dependency shared by adjacent published versions is one incompatibility.

The provider (an RwDependencyResolver) answers a dependency's versions, the version it prefers, what a version depends on, and whether a dependency takes part in solving; see its 'solving' methods.
"
Class {
	#name : 'RwPubGrubSolver',
	#superclass : 'Object',
	#instVars : [
		'provider',
		'root',
		'packages',
		'incompatibilities',
		'solution',
		'dependencyIncompatibilities',
		'rawDependencies',
		'admittedDependencies'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubSolver class >> new [

	^ self basicNew initialize

]

{ #category : 'instance creation' }
RwPubGrubSolver class >> provider: anRwDependencyResolver [

	^ self new
		setProvider: anRwDependencyResolver;
		yourself

]

{ #category : 'private' }
RwPubGrubSolver >> addDependenciesOf: anRwPubGrubPackage at: anIndex [
	"Add an incompatibility for each dependency of the version at anIndex that is not yet known, and answer those"

	| added known |
	added := OrderedCollection new.
	known := dependencyIncompatibilities at: anRwPubGrubPackage ifAbsentPut: [ OrderedCollection new ].
	(self admittedDependenciesOf: anRwPubGrubPackage at: anIndex)
		do: [ :dependency | 
			(known
				anySatisfy: [ :each | each first = dependency and: [ anRwPubGrubPackage includesVersionAt: anIndex in: each last terms first bits ] ])
				ifFalse: [ 
					| incompatibility |
					incompatibility := self
						addDependency: dependency
						of:
							(RwPubGrubTerm
								package: anRwPubGrubPackage
								bits: (self dependerBitsFor: dependency of: anRwPubGrubPackage at: anIndex)
								label: nil)
						declaredBy: anRwPubGrubPackage name
						dependerLabel: nil.
					known add: { dependency. incompatibility }.
					added add: incompatibility ] ].
	^ added

]

{ #category : 'private' }
RwPubGrubSolver >> addDependency: anRwProjectDependency of: dependerTerm declaredBy: declarerOrNil dependerLabel: aStringOrNil [

	| incompatibility |
	incompatibility := RwPubGrubIncompatibility
		dependencyOf: dependerTerm
		on:
			(RwPubGrubTerm
				package: (self packageFor: anRwProjectDependency declaredBy: declarerOrNil)
				requirement: anRwProjectDependency requirement)
		dependerLabel: aStringOrNil.
	self addIncompatibility: incompatibility.
	^ incompatibility

]

{ #category : 'private' }
RwPubGrubSolver >> addIncompatibility: anRwPubGrubIncompatibility [

	anRwPubGrubIncompatibility terms
		do: [ :each | (incompatibilities at: each package ifAbsentPut: [ OrderedCollection new ]) add: anRwPubGrubIncompatibility ]

]

{ #category : 'private' }
RwPubGrubSolver >> admittedDependenciesOf: anRwPubGrubPackage at: anIndex [
	"The dependencies of the version at anIndex that take part in solving"

	^ (admittedDependencies at: anRwPubGrubPackage ifAbsentPut: [ Dictionary new ])
		at: anIndex
		ifAbsentPut: [ 
			(self rawDependenciesOf: anRwPubGrubPackage at: anIndex)
				select: [ :each | provider solverAdmits: each declaredBy: anRwPubGrubPackage name ] ]

]

{ #category : 'private' }
RwPubGrubSolver >> choosePackageVersion [
	"Decide a version of a package that must be selected and has none yet, and answer the package to propagate from; answer nil when every such package has a version"

	| candidates package indices index newIncompatibilities |
	candidates := solution undecidedPackages.
	candidates isEmpty
		ifTrue: [ ^ nil ].
	package := candidates first.
	indices := self indicesAllowedFor: package.
	candidates
		do: [ :each | 
			| eachIndices |
			eachIndices := self indicesAllowedFor: each.
			eachIndices size < indices size
				ifTrue: [ 
					package := each.
					indices := eachIndices ] ].
	indices isEmpty
		ifTrue: [ 
			self addIncompatibility: (RwPubGrubIncompatibility noVersions: (solution termFor: package)).
			^ package ].
	index := self preferredIndexOf: package among: indices.
	newIncompatibilities := self addDependenciesOf: package at: index.
	(newIncompatibilities
		anySatisfy: [ :incompatibility | 
			(incompatibility terms anySatisfy: [ :term | term package ~~ package and: [ (solution satisfies: term) not ] ]) not ])
		ifFalse: [ solution decide: package versionAt: index ].
	^ package

]

{ #category : 'private' }
RwPubGrubSolver >> dependerBitsFor: anRwProjectDependency of: anRwPubGrubPackage at: anIndex [
	"The version at anIndex and the adjacent published versions that have the same dependency (see RwPubGrubPackage>>dependerBitsFrom:to:)"

	| lower upper |
	lower := anIndex.
	[ lower > 1 and: [ self version: lower - 1 of: anRwPubGrubPackage dependsOn: anRwProjectDependency ] ] whileTrue: [ lower := lower - 1 ].
	upper := anIndex.
	[ upper < anRwPubGrubPackage versions size and: [ self version: upper + 1 of: anRwPubGrubPackage dependsOn: anRwProjectDependency ] ]
		whileTrue: [ upper := upper + 1 ].
	^ anRwPubGrubPackage dependerBitsFrom: lower to: upper

]

{ #category : 'private' }
RwPubGrubSolver >> fail: anRwPubGrubIncompatibility [

	| explanation |
	explanation := RwPubGrubExplainer explain: anRwPubGrubIncompatibility.
	^ RwDependencyConflict new
		explanation: explanation;
		signal: explanation

]

{ #category : 'private' }
RwPubGrubSolver >> indicesAllowedFor: anRwPubGrubPackage [

	^ anRwPubGrubPackage indicesIn: (solution termFor: anRwPubGrubPackage) bits

]

{ #category : 'initialization' }
RwPubGrubSolver >> initialize [

	packages := Dictionary new.
	incompatibilities := IdentityDictionary new.
	dependencyIncompatibilities := IdentityDictionary new.
	rawDependencies := IdentityDictionary new.
	admittedDependencies := IdentityDictionary new

]

{ #category : 'private' }
RwPubGrubSolver >> packageFor: anRwProjectDependency declaredBy: declarerOrNil [
	"The package for anRwProjectDependency's identity, made (asking the provider for its versions) the first time it is met. A dependency on the same identity at another url conflicts."

	| key package |
	key := anRwProjectDependency identity asLowercase.
	package := packages at: key ifAbsent: [ nil ].
	package
		ifNotNil: [ 
			package dependency url = anRwProjectDependency url
				ifFalse: [ 
					provider
						solverConflictBetween: package dependency
						declaredBy: package declarer
						and: anRwProjectDependency
						declaredBy: declarerOrNil ].
			^ package ].
	package := RwPubGrubPackage name: anRwProjectDependency identity versions: (provider solverVersionsFor: anRwProjectDependency).
	package dependency: anRwProjectDependency declarer: declarerOrNil.
	^ packages at: key put: package

]

{ #category : 'private' }
RwPubGrubSolver >> preferredIndexOf: anRwPubGrubPackage among: indices [
	"The index of the version the provider prefers if it is among indices, else of the newest"

	| preferred |
	preferred := provider solverPreferredVersionFor: anRwPubGrubPackage dependency.
	preferred
		ifNotNil: [ 
			indices
				do: [ :each | 
					(anRwPubGrubPackage versionAt: each) = preferred
						ifTrue: [ ^ each ] ] ].
	^ indices last

]

{ #category : 'private' }
RwPubGrubSolver >> propagate: anRwPubGrubPackage [
	"Unit propagation: derive what the incompatibilities on changed packages force, resolving conflicts as they arise"

	| changed |
	changed := OrderedCollection with: anRwPubGrubPackage.
	[ changed isEmpty ] whileFalse: [ self propagateIncompatibilitiesOf: changed removeFirst into: changed ]

]

{ #category : 'private' }
RwPubGrubSolver >> propagateIncompatibilitiesOf: anRwPubGrubPackage into: changed [
	"Newest first, since conflict resolution derives more general incompatibilities later"

	(incompatibilities at: anRwPubGrubPackage ifAbsent: [ #() ]) copy
		reverseDo: [ :incompatibility | 
			| result |
			result := self propagateIncompatibility: incompatibility.
			result == #conflict
				ifTrue: [ 
					| rootCause package |
					rootCause := self resolveConflict: incompatibility.
					package := self propagateIncompatibility: rootCause.
					(package isKindOf: RwPubGrubPackage)
						ifFalse: [ self error: 'Conflict resolution derived ' , rootCause printString , ', which the partial solution does not almost satisfy' ].
					changed
						removeAll: changed copy;
						add: package.
					^ self ].
			(result notNil and: [ (changed includes: result) not ])
				ifTrue: [ changed add: result ] ]

]

{ #category : 'private' }
RwPubGrubSolver >> propagateIncompatibility: anRwPubGrubIncompatibility [
	"If the partial solution satisfies every term but one, which it is inconclusive for, derive that term's negation and answer its package; answer #conflict if it satisfies every term, else nil"

	| unsatisfied |
	unsatisfied := nil.
	anRwPubGrubIncompatibility terms
		do: [ :term | 
			| relation |
			relation := solution relationTo: term.
			relation == #contradicts
				ifTrue: [ ^ nil ].
			relation == #inconclusive
				ifTrue: [ 
					unsatisfied ifNotNil: [ ^ nil ].
					unsatisfied := term ] ].
	unsatisfied ifNil: [ ^ #conflict ].
	solution derive: unsatisfied negate cause: anRwPubGrubIncompatibility.
	^ unsatisfied package

]

{ #category : 'private' }
RwPubGrubSolver >> rawDependenciesOf: anRwPubGrubPackage at: anIndex [

	^ (rawDependencies at: anRwPubGrubPackage ifAbsentPut: [ Dictionary new ])
		at: anIndex
		ifAbsentPut: [ provider solverDependenciesOf: anRwPubGrubPackage dependency commit: (anRwPubGrubPackage commitAt: anIndex) ]

]

{ #category : 'private' }
RwPubGrubSolver >> resolveConflict: anRwPubGrubIncompatibility [
	"Conflict resolution: derive the root cause of anRwPubGrubIncompatibility being satisfied, backjump to where it lets propagation derive something new, and answer it. Signal an RwDependencyConflict if the root package cannot be selected."

	| incompatibility isNew |
	incompatibility := anRwPubGrubIncompatibility.
	isNew := false.
	[ incompatibility isFailure ]
		whileFalse: [ 
			| mostRecentTerm mostRecentSatisfier difference previousSatisfierLevel newTerms |
			mostRecentTerm := nil.
			mostRecentSatisfier := nil.
			difference := nil.
			previousSatisfierLevel := 1.
			incompatibility terms
				do: [ :term | 
					| satisfier |
					satisfier := solution satisfier: term.
					mostRecentSatisfier
						ifNil: [ 
							mostRecentTerm := term.
							mostRecentSatisfier := satisfier ]
						ifNotNil: [ 
							mostRecentSatisfier index < satisfier index
								ifTrue: [ 
									previousSatisfierLevel := previousSatisfierLevel max: mostRecentSatisfier decisionLevel.
									mostRecentTerm := term.
									mostRecentSatisfier := satisfier.
									difference := nil ]
								ifFalse: [ previousSatisfierLevel := previousSatisfierLevel max: satisfier decisionLevel ] ].
					mostRecentTerm == term
						ifTrue: [ 
							difference := mostRecentSatisfier term difference: mostRecentTerm.
							difference isEmpty
								ifTrue: [ difference := nil ]
								ifFalse: [ previousSatisfierLevel := previousSatisfierLevel max: (solution satisfier: difference negate) decisionLevel ] ] ].
			(previousSatisfierLevel < mostRecentSatisfier decisionLevel or: [ mostRecentSatisfier isDecision ])
				ifTrue: [ 
					solution backtrack: previousSatisfierLevel.
					isNew
						ifTrue: [ self addIncompatibility: incompatibility ].
					^ incompatibility ].
			newTerms := OrderedCollection new.
			incompatibility terms
				do: [ :each | 
					each == mostRecentTerm
						ifFalse: [ newTerms add: each ] ].
			mostRecentSatisfier cause terms
				do: [ :each | 
					each package == mostRecentSatisfier term package
						ifFalse: [ newTerms add: each ] ].
			difference ifNotNil: [ newTerms add: difference negate ].
			incompatibility := RwPubGrubIncompatibility terms: newTerms causes: { incompatibility. (mostRecentSatisfier cause) }.
			isNew := true ].
	^ self fail: incompatibility

]

{ #category : 'private' }
RwPubGrubSolver >> setProvider: anRwDependencyResolver [

	provider := anRwDependencyResolver

]

{ #category : 'solving' }
RwPubGrubSolver >> solve: anArray [
	"anArray holds pairs of a dependency of the root package and nil, or the identity of a dependency the top-level project pins by #branch, #commit or #localPath that declares it. Answer, in the order decided, pairs of a package (an RwPubGrubPackage) and the index of its chosen version."

	| next |
	root := RwPubGrubPackage root.
	solution := RwPubGrubPartialSolution new.
	solution decide: root versionAt: 1.
	anArray
		do: [ :each | 
			self
				addDependency: each first
				of: (RwPubGrubTerm package: root bits: (root bitForVersionAt: 1) label: nil)
				declaredBy: each last
				dependerLabel: each last ].
	next := root.
	[ next notNil ]
		whileTrue: [ 
			self propagate: next.
			next := self choosePackageVersion ].
	^ solution decisions reject: [ :each | each first isRoot ]

]

{ #category : 'private' }
RwPubGrubSolver >> version: anIndex of: anRwPubGrubPackage dependsOn: anRwProjectDependency [
	"True when the version at anIndex has anRwProjectDependency too. A version whose dependencies cannot be read is taken not to."

	^ ([ self rawDependenciesOf: anRwPubGrubPackage at: anIndex ] on: Error do: [ :ex | ex return: #() ])
		includes: anRwProjectDependency

]

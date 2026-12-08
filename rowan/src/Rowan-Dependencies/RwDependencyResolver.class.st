"
Resolves the dependencies of a project to pins: an RwResolvedDependencies, the lock file rowan/resolved.ston.

Every declared dependency is resolved, whatever the conditions of the components that use it, and there is one pin per identity. Version requirements (#exact and ranges) are resolved by PubGrub (RwPubGrubSolver): the newest versions that satisfy every requirement of the top-level project and of each dependency chosen, asked of the source at the commit chosen. If there are none, the resolve signals an RwDependencyConflict whose explanation is PubGrub's derivation, naming the requirements and who declared them.

A top-level #branch, #commit or #localPath is pinned as it says, and overrides what other dependencies need for that identity, as the root project may in SwiftPM; the dependencies it declares are requirements of the top-level project's, declared by it. #branch, #commit and #localPath are allowed only in the top-level project. Pins for dependencies that only other dependencies need are transitive.

Each pin lists who requires it (RwDependencyPin>>requiredBy): the top-level project, by the name given with projectName:, and each pinned dependency that declares it, by identity. What a dependency declares is asked of the source once per commit.

A previous pin (from the lock file) is kept while it still satisfies its dependency, unless #update: names it (nil names them all): a #branch or #commit pin while it names the same branch or commit, and a version pin while the requirements allow its version, which PubGrub then prefers to the newest.

A dependency that the fixed: block claims, a project the GemStone product ships, is left to that block: it is neither pinned nor followed.

Use one source for a whole resolve: RwGitDependencySource fetches each repository once per instance.
"
Class {
	#name : 'RwDependencyResolver',
	#superclass : 'Object',
	#instVars : [
		'source',
		'updateAll',
		'updateIdentities',
		'fixed',
		'previous',
		'overriddenIdentities',
		'projectName',
		'dependenciesByCommit'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwDependencyResolver class >> new [

	^ self basicNew initialize

]

{ #category : 'instance creation' }
RwDependencyResolver class >> source: anRwDependencySource [

	^ self new
		setSource: anRwDependencySource;
		yourself

]

{ #category : 'private' }
RwDependencyResolver >> checkKindOf: aDependency declaredBy: declarerOrNil [
	"Signal an Error for a #branch, #commit or #localPath that a dependency declares"

	(aDependency requirement isNil and: [ declarerOrNil notNil ])
		ifTrue: [ 
			self
				error:
					declarerOrNil printString , ' declares ' , aDependency identity printString , ' by '
						, (self kindNameOf: aDependency) , ', which only the top-level project may use' ]

]

{ #category : 'private' }
RwDependencyResolver >> checkUpdatedIdentitiesIn: resolvedDependencies previous: previousDependencies [
	"Signal an Error for an identity #update: names that is neither declared nor locked"

	updateIdentities asSortedCollection
		do: [ :identity | 
			((resolvedDependencies pinFor: identity) isNil and: [ (previousDependencies pinFor: identity) isNil ])
				ifTrue: [ self error: 'Cannot update ' , identity printString , ': it is neither a dependency nor in the lock file' ] ]

]

{ #category : 'private' }
RwDependencyResolver >> dependenciesOf: aDependency commit: aCommitStringOrNil [
	"aDependency's own dependencies at aCommitStringOrNil (nil for a local dependency), asked of the source once"

	^ dependenciesByCommit
		at: aDependency identity asLowercase , '@' , (aCommitStringOrNil ifNil: [ '' ])
		ifAbsentPut: [ source projectDependenciesFor: aDependency commit: aCommitStringOrNil ]

]

{ #category : 'private' }
RwDependencyResolver >> dependencyForPin: aPin [
	"A dependency on exactly what aPin pins, to ask the source about"

	| spec |
	spec := Dictionary new.
	aPin isLocal
		ifTrue: [ spec at: #localPath put: aPin localPath ]
		ifFalse: [ 
			spec
				at: #url put: aPin url;
				at: #commit put: aPin commit ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwDependencyResolver >> describe: aDependency declaredBy: declarerOrNil [

	^ (self describeDeclarer: declarerOrNil) , ' needs ' , (self describeRequirementOf: aDependency)

]

{ #category : 'private' }
RwDependencyResolver >> describeDeclarer: declarerOrNil [

	^ declarerOrNil
		ifNil: [ 'the top-level project' ]
		ifNotNil: [ declarerOrNil printString ]

]

{ #category : 'private' }
RwDependencyResolver >> describeRequirementOf: aDependency [

	| where |
	aDependency url ifNil: [ ^ 'the local checkout ' , aDependency localPath printString ].
	where := ' of ' , aDependency url.
	aDependency requirement ifNotNil: [ :requirement | ^ requirement printString , where ].
	aDependency branch ifNotNil: [ :branch | ^ 'branch ' , branch printString , where ].
	^ 'commit ' , aDependency commit printString , where

]

{ #category : 'accessing' }
RwDependencyResolver >> fixed: aBlock [
	"aBlock is evaluated with each dependency met and who declared it (nil for the top-level project), and answers true for a dependency on a project the GemStone product ships, which the resolver neither pins nor follows: aBlock checks it"

	fixed := aBlock

]

{ #category : 'initialization' }
RwDependencyResolver >> initialize [

	updateAll := false.
	dependenciesByCommit := Dictionary new.
	updateIdentities := OrderedCollection new.
	fixed := [ :dependency :declarer | false ]

]

{ #category : 'private' }
RwDependencyResolver >> isUpdating: identity [

	^ updateAll or: [ updateIdentities anySatisfy: [ :each | each asLowercase = identity asLowercase ] ]

]

{ #category : 'private' }
RwDependencyResolver >> keptPinFor: aDependency previous: anRwResolvedDependencies [
	"Answer the previous pin for aDependency if it is to be kept, else nil"

	| pin |
	(self isUpdating: aDependency identity)
		ifTrue: [ ^ nil ].
	pin := anRwResolvedDependencies pinFor: aDependency identity.
	pin ifNil: [ ^ nil ].
	^ (pin satisfies: aDependency)
		ifTrue: [ pin ]
		ifFalse: [ nil ]

]

{ #category : 'private' }
RwDependencyResolver >> kindNameOf: aDependency [

	aDependency branch ifNotNil: [ ^ '#branch' ].
	aDependency commit ifNotNil: [ ^ '#commit' ].
	^ '#localPath'

]

{ #category : 'private' }
RwDependencyResolver >> newPinFor: aDependency [
	"A spec for a pin of a #branch, #commit or #localPath dependency"

	| spec |
	spec := Dictionary new.
	aDependency url ifNil: [ ^ spec at: #localPath put: aDependency localPath; yourself ].
	spec at: #url put: aDependency url.
	aDependency branch
		ifNotNil: [ :branch | 
			^ spec
				at: #branch put: branch;
				at: #commit put: (source commitFor: aDependency ref: branch);
				yourself ].
	^ spec
		at: #commit put: (source commitFor: aDependency ref: aDependency commit);
		yourself

]

{ #category : 'private' }
RwDependencyResolver >> overridePinFor: aDependency [
	"The pin for a top-level #branch, #commit or #localPath: the previous pin if it is kept, else a new one"

	| spec |
	spec := Dictionary new.
	(self keptPinFor: aDependency previous: previous)
		ifNotNil: [ :kept | kept asSpec keysAndValuesDo: [ :key :value | spec at: key put: value ] ]
		ifNil: [ spec := self newPinFor: aDependency ].
	spec at: #identity put: aDependency identity.
	spec removeKey: #transitive ifAbsent: [  ].
	^ RwDependencyPin fromSpec: spec

]

{ #category : 'private' }
RwDependencyResolver >> previousVersionPinFor: aDependency [
	"The previous pin for aDependency if it pins a version at aDependency's url and #update: does not name it, else nil"

	| pin |
	(self isUpdating: aDependency identity)
		ifTrue: [ ^ nil ].
	pin := previous pinFor: aDependency identity.
	^ (pin notNil and: [ pin version notNil and: [ pin url = aDependency url ] ])
		ifTrue: [ pin ]
		ifFalse: [ nil ]

]

{ #category : 'accessing' }
RwDependencyResolver >> projectName: aString [
	"The name of the top-level project, which the pins of its own dependencies list as requiring them"

	projectName := aString

]

{ #category : 'private' }
RwDependencyResolver >> requiredByIn: resolvedDependencies topLevel: topLevelDependencies [
	"resolvedDependencies with each pin listing who requires it: projectName for those of topLevelDependencies, and the identity of each pin whose dependency declares it"

	| names result |
	names := Dictionary new.
	topLevelDependencies
		do: [ :each | 
			(resolvedDependencies pinFor: each identity)
				ifNotNil: [ :pin | (names at: pin identity asLowercase ifAbsentPut: [ OrderedCollection new ]) add: projectName ] ].
	resolvedDependencies pins
		do: [ :requirer | 
			(self dependenciesOf: (self dependencyForPin: requirer) commit: requirer commit)
				do: [ :each | 
					(resolvedDependencies pinFor: each identity)
						ifNotNil: [ :pin | (names at: pin identity asLowercase ifAbsentPut: [ OrderedCollection new ]) add: requirer identity ] ] ].
	result := RwResolvedDependencies new.
	resolvedDependencies pins
		do: [ :pin | 
			result
				addPin:
					(RwDependencyPin
						fromSpec:
							(pin asSpec
								at: #requiredBy put: (names at: pin identity asLowercase ifAbsent: [ #() ]) asArray;
								yourself)) ].
	^ result

]

{ #category : 'resolving' }
RwDependencyResolver >> resolve: topLevelDependencies previous: anRwResolvedDependenciesOrNil [
	"Answer an RwResolvedDependencies with a pin for each of topLevelDependencies and for each dependency they need. Signal an RwDependencyConflict if no set of pins satisfies them all."

	| resolved queue requirements topLevelIdentities |
	projectName
		ifNil: [ self error: 'Cannot resolve without the name of the top-level project (projectName:), which the pins of its dependencies list as requiring them' ].
	previous := anRwResolvedDependenciesOrNil ifNil: [ RwResolvedDependencies new ].
	resolved := RwResolvedDependencies new.
	overriddenIdentities := Set new.
	topLevelDependencies
		do: [ :each | 
			each requirement
				ifNil: [ overriddenIdentities add: each identity asLowercase ] ].
	requirements := OrderedCollection new.
	topLevelIdentities := Set new.
	queue := OrderedCollection new.
	topLevelDependencies do: [ :each | queue add: { each. nil } ].
	[ queue isEmpty ]
		whileFalse: [ 
			| entry dependency declarer |
			entry := queue removeFirst.
			dependency := entry first.
			declarer := entry last.
			(self solverAdmits: dependency declaredBy: declarer)
				ifTrue: [ 
					dependency requirement
						ifNil: [ 
							(resolved pinFor: dependency identity)
								ifNil: [ 
									| pin |
									pin := resolved addPin: (self overridePinFor: dependency).
									(self dependenciesOf: dependency commit: pin commit)
										do: [ :each | queue add: { each. dependency identity } ] ] ]
						ifNotNil: [ 
							requirements add: { dependency. declarer }.
							declarer ifNil: [ topLevelIdentities add: dependency identity asLowercase ] ] ] ].
	requirements notEmpty
		ifTrue: [ 
			((RwPubGrubSolver provider: self) solve: requirements asArray)
				do: [ :each | 
					| package index |
					package := each first.
					index := each last.
					resolved
						addPin:
							(RwDependencyPin
								fromSpec:
									(Dictionary new
										at: #identity put: package dependency identity;
										at: #url put: package dependency url;
										at: #version put: (package versionAt: index) printString;
										at: #commit put: (package commitAt: index);
										at: #transitive put: (topLevelIdentities includes: package dependency identity asLowercase) not;
										yourself)) ] ].
	self checkUpdatedIdentitiesIn: resolved previous: previous.
	^ self requiredByIn: resolved topLevel: topLevelDependencies

]

{ #category : 'private' }
RwDependencyResolver >> setSource: anRwDependencySource [

	source := anRwDependencySource

]

{ #category : 'private' }
RwDependencyResolver >> signalConflict: explanationString [

	^ RwDependencyConflict new
		explanation: explanationString;
		signal: explanationString

]

{ #category : 'solving' }
RwDependencyResolver >> solverAdmits: aDependency declaredBy: declarerOrNil [
	"True when aDependency, declared by declarerOrNil (nil for the top-level project), is to be resolved: unless the fixed: block claims it, or the top-level project overrides its identity. Signal an Error for a #branch, #commit or #localPath declared by a dependency."

	(fixed value: aDependency value: declarerOrNil)
		ifTrue: [ ^ false ].
	self checkKindOf: aDependency declaredBy: declarerOrNil.
	^ aDependency requirement isNil or: [ (overriddenIdentities includes: aDependency identity asLowercase) not ]

]

{ #category : 'solving' }
RwDependencyResolver >> solverConflictBetween: aDependency declaredBy: declarerOrNil and: anotherDependency declaredBy: anotherDeclarerOrNil [

	^ self
		signalConflict:
			'Conflicting requirements for ' , aDependency identity printString , ': '
				, (self describe: aDependency declaredBy: declarerOrNil) , ', but '
				, (self describe: anotherDependency declaredBy: anotherDeclarerOrNil)

]

{ #category : 'solving' }
RwDependencyResolver >> solverDependenciesOf: aDependency commit: aCommitString [

	^ self dependenciesOf: aDependency commit: aCommitString

]

{ #category : 'solving' }
RwDependencyResolver >> solverPreferredVersionFor: aDependency [
	"The version of the previous pin for aDependency, if it is kept while allowed"

	^ (self previousVersionPinFor: aDependency) ifNotNil: [ :pin | pin version asRwSemanticVersionNumber ]

]

{ #category : 'solving' }
RwDependencyResolver >> solverVersionsFor: aDependency [
	"The source's versions of aDependency, oldest first, with the previous pin's version at the pin's commit"

	| versions pin version index |
	versions := (source versionsFor: aDependency) asOrderedCollection.
	pin := self previousVersionPinFor: aDependency.
	pin ifNil: [ ^ versions asArray ].
	version := pin version asRwSemanticVersionNumber.
	index := versions findFirst: [ :each | each first = version ].
	index = 0
		ifTrue: [ 
			index := versions findFirst: [ :each | version < each first ].
			index = 0
				ifTrue: [ versions addLast: { version. pin commit } ]
				ifFalse: [ versions add: { version. pin commit } beforeIndex: index ] ]
		ifFalse: [ versions at: index put: { version. pin commit } ].
	^ versions asArray

]

{ #category : 'resolving' }
RwDependencyResolver >> update: identitiesOrNil [
	"Drop the previous pins for identitiesOrNil (all of them when nil) before the next resolve, so they are resolved again. The resolve signals an Error for an identity that is neither declared nor locked."

	identitiesOrNil
		ifNil: [ updateAll := true ]
		ifNotNil: [ updateIdentities addAll: identitiesOrNil ]

]

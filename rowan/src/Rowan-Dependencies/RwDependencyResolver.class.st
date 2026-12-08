"
Resolves the dependencies of a project to pins: an RwResolvedDependencies, the lock file rowan/resolved.ston.

The top-level dependencies are resolved first, then the dependencies each resolved dependency declares (asked of the source at the commit it was resolved to), and so on. Every declared dependency is resolved, whatever the conditions of the components that use it. There is one pin per identity: a dependency reached again must agree with the pin already made for it, or the resolve signals an RwDependencyConflict that names both requirements and who declared them. The exception is a top-level #branch, #commit or #localPath, which overrides what other dependencies need for that identity, as the root project may in SwiftPM.

A previous pin (from the lock file) is kept while it still satisfies its dependency, unless #update: names it (nil names them all).

#branch, #commit and #localPath are allowed only in the top-level project. Pins for dependencies that only other dependencies need are transitive.

A dependency that the fixed: block claims, a project the GemStone product ships, is left to that block: it is neither pinned nor followed.

This is step 1 of the resolver: a version requirement must be #exact. Ranges need the PubGrub resolver.

Use one source for a whole resolve: RwGitDependencySource fetches each repository once per instance.
"
Class {
	#name : 'RwDependencyResolver',
	#superclass : 'Object',
	#instVars : [
		'source',
		'updateAll',
		'updateIdentities',
		'fixed'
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
RwDependencyResolver >> check: aDependency declaredBy: declarerOrNil against: anArray [
	"anArray holds the pin already made for aDependency's identity, the dependency it was made for, and who declared that. A top-level #branch, #commit or #localPath overrides what other dependencies need (top-level dependencies are resolved first)."

	(anArray last isNil and: [ (anArray at: 2) requirement isNil ])
		ifTrue: [ ^ self ].
	(anArray first satisfies: aDependency)
		ifTrue: [ ^ self ].
	self
		signalConflict:
			'Conflicting requirements for ' , aDependency identity printString , ': '
				, (self describe: (anArray at: 2) declaredBy: anArray last) , ', but '
				, (self describe: aDependency declaredBy: declarerOrNil)

]

{ #category : 'private' }
RwDependencyResolver >> checkKindOf: aDependency declaredBy: declarerOrNil [

	| requirement |
	requirement := aDependency requirement.
	requirement
		ifNil: [ 
			declarerOrNil
				ifNotNil: [ 
					self
						error:
							declarerOrNil printString , ' declares ' , aDependency identity printString , ' by '
								, (self kindNameOf: aDependency) , ', which only the top-level project may use' ].
			^ self ].
	requirement isExact
		ifFalse: [ 
			self
				error:
					'Cannot resolve ' , aDependency identity printString , ' (' , requirement printString
						, '): ranges need the PubGrub resolver' ]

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
RwDependencyResolver >> newPinFor: aDependency declaredBy: declarerOrNil [

	| spec version pair |
	spec := Dictionary new.
	aDependency url ifNil: [ ^ spec at: #localPath put: aDependency localPath; yourself ].
	spec at: #url put: aDependency url.
	aDependency branch
		ifNotNil: [ :branch | 
			^ spec
				at: #branch put: branch;
				at: #commit put: (source commitFor: aDependency ref: branch);
				yourself ].
	aDependency commit
		ifNotNil: [ :commit | 
			^ spec
				at: #commit put: (source commitFor: aDependency ref: commit);
				yourself ].
	version := aDependency requirement lower.
	pair := (source versionsFor: aDependency)
		detect: [ :each | each first = version ]
		ifNone: [ 
			self
				signalConflict:
					'There is no version ' , version printString , ' of ' , aDependency identity printString , ': '
						, (self describe: aDependency declaredBy: declarerOrNil) ].
	^ spec
		at: #version put: version printString;
		at: #commit put: pair last;
		yourself

]

{ #category : 'private' }
RwDependencyResolver >> pinFor: aDependency declaredBy: declarerOrNil previous: anRwResolvedDependencies [
	"Answer the previous pin if it is kept, else a new one; transitive when another dependency declared aDependency"

	| spec |
	spec := Dictionary new.
	(self keptPinFor: aDependency previous: anRwResolvedDependencies)
		ifNotNil: [ :kept | kept asSpec keysAndValuesDo: [ :key :value | spec at: key put: value ] ]
		ifNil: [ spec := self newPinFor: aDependency declaredBy: declarerOrNil ].
	spec at: #identity put: aDependency identity.
	spec removeKey: #transitive ifAbsent: [  ].
	declarerOrNil ifNotNil: [ spec at: #transitive put: true ].
	^ RwDependencyPin fromSpec: spec

]

{ #category : 'resolving' }
RwDependencyResolver >> resolve: topLevelDependencies previous: anRwResolvedDependenciesOrNil [
	"Answer an RwResolvedDependencies with a pin for each of topLevelDependencies and for each dependency they need. Signal an RwDependencyConflict if no set of pins satisfies them all."

	| previous resolved chosen queue |
	previous := anRwResolvedDependenciesOrNil ifNil: [ RwResolvedDependencies new ].
	resolved := RwResolvedDependencies new.
	chosen := Dictionary new.
	queue := OrderedCollection new.
	topLevelDependencies do: [ :each | queue add: { each. nil } ].
	[ queue isEmpty ]
		whileFalse: [ 
			| entry dependency declarer key |
			entry := queue removeFirst.
			dependency := entry first.
			declarer := entry last.
			(fixed value: dependency value: declarer)
				ifFalse: [ 
					self checkKindOf: dependency declaredBy: declarer.
					key := dependency identity asLowercase.
					(chosen at: key ifAbsent: [ nil ])
						ifNotNil: [ :choice | self check: dependency declaredBy: declarer against: choice ]
						ifNil: [ 
							| pin |
							pin := self pinFor: dependency declaredBy: declarer previous: previous.
							chosen at: key put: { pin. dependency. declarer }.
							resolved addPin: pin.
							(source projectDependenciesFor: dependency commit: pin commit)
								do: [ :each | queue add: { each. dependency identity } ] ] ] ].
	self checkUpdatedIdentitiesIn: resolved previous: previous.
	^ resolved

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

{ #category : 'resolving' }
RwDependencyResolver >> update: identitiesOrNil [
	"Drop the previous pins for identitiesOrNil (all of them when nil) before the next resolve, so they are resolved again. The resolve signals an Error for an identity that is neither declared nor locked."

	identitiesOrNil
		ifNil: [ updateAll := true ]
		ifNotNil: [ updateIdentities addAll: identitiesOrNil ]

]

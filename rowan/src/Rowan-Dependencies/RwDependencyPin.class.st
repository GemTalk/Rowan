"
One entry of the #pins of rowan/resolved.ston: where a dependency was resolved to.

A pin names the dependency by its identity (see RwProjectDependency) and its #url, with the #version (a semantic version, when picked by a requirement), the #branch (for a branch dependency) and the #commit it was resolved at. A pin for a #localPath dependency has the #localPath and no url, version, branch or commit.

A pin for a project that only another dependency needs is transitive and is written with #transitive : true; a pin without it is for a dependency of the top-level project.

#requiredBy, written last, lists who requires the pinned project: the top-level project's name if it depends on it directly, and the #identity of each pinned dependency that requires it, sorted without regard to case and without duplicates.
"
Class {
	#name : 'RwDependencyPin',
	#superclass : 'Object',
	#instVars : [
		'identity',
		'url',
		'localPath',
		'version',
		'branch',
		'commit',
		'transitive',
		'requiredBy'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwDependencyPin class >> fromSpec: aDictionary [
	"Answer the pin described by aDictionary (Symbol or String keys). Signal an Error if it is not a valid pin."

	^ self new
		setSpec: aDictionary;
		yourself

]

{ #category : 'instance creation' }
RwDependencyPin class >> new [

	^ self basicNew initialize

]

{ #category : 'accessing' }
RwDependencyPin >> asSpec [
	"Answer the map as written to resolved.ston, with its keys in a fixed order"

	| map |
	map := GsTonelOrderedDictionary new.
	map at: #identity put: identity.
	url ifNotNil: [ map at: #url put: url ].
	localPath ifNotNil: [ map at: #localPath put: localPath ].
	version ifNotNil: [ map at: #version put: version ].
	branch ifNotNil: [ map at: #branch put: branch ].
	commit ifNotNil: [ map at: #commit put: commit ].
	transitive
		ifTrue: [ map at: #transitive put: true ].
	requiredBy isEmpty
		ifFalse: [ map at: #requiredBy put: requiredBy ].
	^ map

]

{ #category : 'accessing' }
RwDependencyPin >> branch [
	"The branch a #branch dependency was resolved on, or nil"

	^ branch

]

{ #category : 'accessing' }
RwDependencyPin >> commit [

	^ commit

]

{ #category : 'accessing' }
RwDependencyPin >> identity [

	^ identity

]

{ #category : 'initialization' }
RwDependencyPin >> initialize [

	transitive := false.
	requiredBy := #()

]

{ #category : 'testing' }
RwDependencyPin >> isLocal [

	^ localPath notNil

]

{ #category : 'testing' }
RwDependencyPin >> isTransitive [

	^ transitive

]

{ #category : 'accessing' }
RwDependencyPin >> localPath [

	^ localPath

]

{ #category : 'printing' }
RwDependencyPin >> printOn: aStream [

	aStream nextPutAll: 'RwDependencyPin('; nextPutAll: identity printString; nextPut: $)

]

{ #category : 'accessing' }
RwDependencyPin >> requiredBy [
	"The names of who requires the pinned project, sorted without regard to case: the top-level project's name, and the identities of pinned dependencies"

	^ requiredBy

]

{ #category : 'testing' }
RwDependencyPin >> satisfies: aRwProjectDependency [
	"True when the receiver is a pin aRwProjectDependency allows: local at its path, or at its url with a version its requirement allows, its commit, or its branch"

	aRwProjectDependency localPath
		ifNotNil: [ :path | ^ self isLocal and: [ localPath = path ] ].
	(self isLocal or: [ url ~= aRwProjectDependency url ])
		ifTrue: [ ^ false ].
	aRwProjectDependency requirement
		ifNotNil: [ :requirement | ^ version notNil and: [ requirement allows: version asRwSemanticVersionNumber ] ].
	aRwProjectDependency commit
		ifNotNil: [ :aCommit | ^ commit = aCommit ].
	^ branch = aRwProjectDependency branch

]

{ #category : 'private' }
RwDependencyPin >> setSpec: aDictionary [

	| spec |
	spec := Dictionary new.
	aDictionary keysAndValuesDo: [ :key :value | spec at: key asSymbol put: value ].
	identity := spec at: #identity ifAbsent: [ self error: 'A pin needs an #identity' ].
	url := spec at: #url ifAbsent: [ nil ].
	localPath := spec at: #localPath ifAbsent: [ nil ].
	version := spec at: #version ifAbsent: [ nil ].
	branch := spec at: #branch ifAbsent: [ nil ].
	commit := spec at: #commit ifAbsent: [ nil ].
	transitive := (spec at: #transitive ifAbsent: [ false ]) == true.
	requiredBy := self sortedNames: (spec at: #requiredBy ifAbsent: [ #() ]).
	(identity isString and: [ identity notEmpty ])
		ifFalse: [ self error: 'A pin needs an #identity' ].
	(url isNil and: [ localPath isNil ])
		ifTrue: [ self error: 'The pin for ' , identity printString , ' needs a #url or a #localPath' ].
	(localPath notNil and: [ url notNil or: [ version notNil or: [ branch notNil or: [ commit notNil ] ] ] ])
		ifTrue: [ self error: 'The pin for ' , identity printString , ' is local, so has no #url, #version, #branch or #commit' ].
	(localPath isNil and: [ commit isNil ])
		ifTrue: [ self error: 'The pin for ' , identity printString , ' needs a #commit' ]

]

{ #category : 'private' }
RwDependencyPin >> sortedNames: aCollection [
	"aCollection of names, without duplicates (compared without regard to case), sorted without regard to case. Signal an Error unless each is a non-empty String."

	| names |
	((aCollection isKindOf: SequenceableCollection) and: [ aCollection allSatisfy: [ :each | each isString and: [ each notEmpty ] ] ])
		ifFalse: [ self error: 'The #requiredBy of the pin for ' , identity printString , ' is not a list of names' ].
	names := OrderedCollection new.
	aCollection
		do: [ :each | 
			(names anySatisfy: [ :name | name asLowercase = each asLowercase ])
				ifFalse: [ names add: each ] ].
	^ (names asSortedCollection: [ :a :b | a asLowercase <= b asLowercase ]) asArray

]

{ #category : 'accessing' }
RwDependencyPin >> url [

	^ url

]

{ #category : 'accessing' }
RwDependencyPin >> version [
	"A semantic version as a String, or nil for a pin made for a branch, a commit or a local path"

	^ version

]

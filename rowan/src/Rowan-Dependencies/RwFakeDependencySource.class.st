"
A dependency source that answers from an in-memory table instead of git, for resolver tests: for each identity, the versions it has and the commit each names, other refs (such as branches) and the commit each names, and what the dependency depends on at each commit.

A #localPath dependency has no versions or commits; what it depends on is set with #addIdentity:localDependencies:.

Identities are compared without regard to case. Checkouts are not made: #checkoutFor:commit: answers where one would be, under #checkoutRoot.
"
Class {
	#name : 'RwFakeDependencySource',
	#superclass : 'RwDependencySource',
	#instVars : [
		'table',
		'checkoutRoot'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwFakeDependencySource class >> new [

	^ self basicNew initialize

]

{ #category : 'adding' }
RwFakeDependencySource >> addIdentity: identityString localDependencies: aCollection [
	"A #localPath dependency with this identity depends on aCollection (of RwProjectDependency, or Dictionaries describing them). A local dependency has no commits; its dependencies are asked for with a nil commit."

	(self entryFor: identityString) at: #local put: (self dependenciesFrom: aCollection)

]

{ #category : 'adding' }
RwFakeDependencySource >> addIdentity: identityString ref: aBranchOrCommitString commit: aCommitString dependencies: aCollection [
	"aBranchOrCommitString names aCommitString, at which the dependency depends on aCollection (of RwProjectDependency, or Dictionaries describing them)"

	| entry |
	entry := self entryFor: identityString.
	(entry at: #refs) at: aBranchOrCommitString put: aCommitString.
	(entry at: #commits) at: aCommitString put: (self dependenciesFrom: aCollection)

]

{ #category : 'adding' }
RwFakeDependencySource >> addIdentity: identityString version: aVersionString commit: aCommitString dependencies: aCollection [
	"aVersionString (a version tag, such as 1.0.0 or v1.0.0) names aCommitString, at which the dependency depends on aCollection (of RwProjectDependency, or Dictionaries describing them)"

	| version |
	version := RwVersionRequirement versionFromTag: aVersionString.
	version ifNil: [ self error: aVersionString printString , ' is not a version' ].
	((self entryFor: identityString) at: #versions) add: { version. aCommitString }.
	self addIdentity: identityString ref: aVersionString commit: aCommitString dependencies: aCollection

]

{ #category : 'accessing' }
RwFakeDependencySource >> checkoutFor: aDependency commit: aCommitString [

	^ self checkoutRoot / (aDependency identity , '-' , aCommitString)

]

{ #category : 'accessing' }
RwFakeDependencySource >> checkoutRoot [

	^ checkoutRoot

]

{ #category : 'accessing' }
RwFakeDependencySource >> checkoutRoot: aDirectory [

	checkoutRoot := aDirectory asFileReference

]

{ #category : 'accessing' }
RwFakeDependencySource >> commitFor: aDependency ref: aBranchOrCommitString [

	| entry |
	entry := self entryFor: aDependency identity.
	((entry at: #commits) includesKey: aBranchOrCommitString)
		ifTrue: [ ^ aBranchOrCommitString ].
	^ (entry at: #refs)
		at: aBranchOrCommitString
		ifAbsent: [ self error: aBranchOrCommitString printString , ' names no commit of ' , aDependency identity printString ]

]

{ #category : 'private' }
RwFakeDependencySource >> dependenciesFrom: aCollection [

	^ (aCollection
		collect: [ :each |
			(each isKindOf: RwProjectDependency)
				ifTrue: [ each ]
				ifFalse: [ RwProjectDependency fromSpec: each ] ]) asArray

]

{ #category : 'private' }
RwFakeDependencySource >> entryFor: identityString [

	^ table
		at: identityString asLowercase
		ifAbsentPut: [
			Dictionary new
				at: #versions put: OrderedCollection new;
				at: #refs put: Dictionary new;
				at: #commits put: Dictionary new;
				yourself ]

]

{ #category : 'initialization' }
RwFakeDependencySource >> initialize [

	table := Dictionary new.
	checkoutRoot := 'fake-dependency-checkouts' asFileReference

]

{ #category : 'accessing' }
RwFakeDependencySource >> projectDependenciesFor: aDependency commit: aCommitString [

	aDependency url ifNil: [ ^ (self entryFor: aDependency identity) at: #local ifAbsent: [ #() ] ].
	^ ((self entryFor: aDependency identity) at: #commits)
		at: aCommitString
		ifAbsent: [ self error: aCommitString printString , ' is not a commit of ' , aDependency identity printString ]

]

{ #category : 'accessing' }
RwFakeDependencySource >> versionsFor: aDependency [

	^ (((self entryFor: aDependency identity) at: #versions) asSortedCollection: [ :a :b | a first <= b first ]) asArray

]

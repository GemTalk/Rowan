"
One entry of the #dependencies array of a project.ston: a project this project depends on, and where to get it.

An entry names its source with #url (a git url) or #localPath (a directory, for development), and exactly one way to pick a version: a requirement (#from, #upToNextMinor, #exact or #range, see RwVersionRequirement), #branch, #commit, or #localPath itself. An optional #loadSpec names the load specification to use for the dependency.

The identity of a dependency is the last component of its url (without .git) or of its local path, compared without regard to case. It is only a handle for the dependency; the dependency's own project name may differ from it.
"
Class {
	#name : 'RwProjectDependency',
	#superclass : 'Object',
	#instVars : [
		'spec',
		'requirement'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwProjectDependency class >> fromSpec: aDictionary [
	"Answer the dependency described by aDictionary (Symbol or String keys). Signal an Error if it is not a valid dependency."

	^ self new
		setSpec: aDictionary;
		yourself

]

{ #category : 'comparing' }
RwProjectDependency >> = anObject [

	^ (anObject isKindOf: RwProjectDependency) and: [ spec = anObject asSpec ]

]

{ #category : 'accessing' }
RwProjectDependency >> asSpec [
	"Answer a copy of the Dictionary as written to project.ston"

	^ spec copy

]

{ #category : 'accessing' }
RwProjectDependency >> branch [

	^ spec at: #branch ifAbsent: [ nil ]

]

{ #category : 'accessing' }
RwProjectDependency >> commit [

	^ spec at: #commit ifAbsent: [ nil ]

]

{ #category : 'comparing' }
RwProjectDependency >> hash [

	^ spec hash

]

{ #category : 'accessing' }
RwProjectDependency >> identity [
	"The last component of the url (without .git) or of the local path"

	| path component |
	path := self url ifNil: [ self localPath ].
	component := path.
	[ component size > 1 and: [ component last = $/ ] ]
		whileTrue: [ component := component copyFrom: 1 to: component size - 1 ].
	(component includes: $/)
		ifTrue: [ component := component copyAfterLast: $/ ].
	(component includes: $:)
		ifTrue: [ component := component copyAfterLast: $: ].
	(component size > 4 and: [ (component copyFrom: component size - 3 to: component size) = '.git' ])
		ifTrue: [ component := component copyFrom: 1 to: component size - 4 ].
	^ component

]

{ #category : 'accessing' }
RwProjectDependency >> loadSpecName [

	^ spec at: #loadSpec ifAbsent: [ nil ]

]

{ #category : 'accessing' }
RwProjectDependency >> localPath [

	^ spec at: #localPath ifAbsent: [ nil ]

]

{ #category : 'printing' }
RwProjectDependency >> printOn: aStream [

	aStream nextPutAll: 'RwProjectDependency('; nextPutAll: self identity; nextPut: $)

]

{ #category : 'accessing' }
RwProjectDependency >> requirement [
	"An RwVersionRequirement, or nil if the dependency is not picked by a requirement"

	^ requirement

]

{ #category : 'private' }
RwProjectDependency >> setSpec: aDictionary [

	| kinds |
	spec := Dictionary new.
	aDictionary keysAndValuesDo: [ :key :value | spec at: key asSymbol put: value ].
	(self url notNil and: [ self localPath notNil ])
		ifTrue: [ self error: 'A dependency may give #url or #localPath, not both' ].
	(self url isNil and: [ self localPath isNil ])
		ifTrue: [ self error: 'A dependency needs a #url or a #localPath' ].
	#(#url #localPath #branch #commit)
		do: [ :key | 
			| value |
			value := spec at: key ifAbsent: [ nil ].
			((value isKindOf: String) and: [ value notEmpty and: [ value first = $- ] ])
				ifTrue: [ self error: 'A dependency''s #' , key , ' may not start with $- (git would read it as an option): ' , value printString ] ].
	requirement := RwVersionRequirement fromDependencySpec: spec.
	kinds := OrderedCollection new.
	requirement notNil
		ifTrue: [ kinds add: 'a version requirement' ].
	self branch notNil
		ifTrue: [ kinds add: '#branch' ].
	self commit notNil
		ifTrue: [ kinds add: '#commit' ].
	(self localPath notNil and: [ self url isNil ])
		ifTrue: [ kinds add: '#localPath' ].
	kinds size = 1
		ifFalse: [ 
			self
				error:
					'A dependency needs exactly one of a version requirement, #branch, #commit or #localPath, not ' , kinds size printString ].
	self identity isEmpty
		ifTrue: [ self error: 'Cannot derive a dependency identity from ' , (self url ifNil: [ self localPath ]) printString ]

]

{ #category : 'accessing' }
RwProjectDependency >> url [

	^ spec at: #url ifAbsent: [ nil ]

]

"
The lock file rowan/resolved.ston of a project: for each of its dependencies, the version and commit it was resolved to (see RwDependencyPin).

The file is written sorted by identity, so that running a write twice gives the same bytes, and a pin's identity is compared without regard to case, as everywhere else. A file that does not exist reads as an empty set of pins. Only the top-level project's file counts.
"
Class {
	#name : 'RwResolvedDependencies',
	#superclass : 'Object',
	#instVars : [
		'pins'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwResolvedDependencies class >> fromSton: stonReader [

	^ self new
		fromSton: stonReader;
		yourself

]

{ #category : 'instance creation' }
RwResolvedDependencies class >> new [

	^ self basicNew initialize

]

{ #category : 'instance creation' }
RwResolvedDependencies class >> readFrom: aFileReference [
	"Answer the resolved dependencies in the file, or an empty instance if there is no file. Signal an Error if the file is not valid."

	| file |
	file := aFileReference asFileReference.
	file exists
		ifFalse: [ ^ self new ].
	file
		readStreamDo: [ :fileStream | 
			| stream |
			stream := ZnBufferedReadStream on: fileStream.	"wrap with buffered stream to bypass https://github.com/GemTalk/FileSystemGs/issues/9"
			^ (STON fromStream: stream) ]

]

{ #category : 'adding' }
RwResolvedDependencies >> addPin: aRwDependencyPin [
	"Signal an Error if there is already a pin with the same identity"

	(self pinFor: aRwDependencyPin identity)
		ifNotNil: [ :existing | 
			self
				error:
					'More than one pin for the dependency ' , existing identity printString , ' (and ' , aRwDependencyPin identity printString , ')' ].
	pins add: aRwDependencyPin.
	^ aRwDependencyPin

]

{ #category : 'ston' }
RwResolvedDependencies >> fromSton: stonReader [

	stonReader
		parseMapDo: [ :key :value | 
			key asSymbol = #pins
				ifTrue: [ value do: [ :each | self addPin: (RwDependencyPin fromSpec: each) ] ] ]

]

{ #category : 'initialization' }
RwResolvedDependencies >> initialize [

	pins := OrderedCollection new

]

{ #category : 'testing' }
RwResolvedDependencies >> isSatisfiedBy: aCollectionOfRwProjectDependency [
	"True when the lock file still holds for the top-level dependencies: each has a pin that its requirement allows, that is at its url and branch or commit, or that is local at its path, and no pin for a top-level dependency has been left behind. Pins of transitive dependencies are not looked at."

	| identities |
	identities := Set new.
	aCollectionOfRwProjectDependency
		do: [ :dependency | 
			identities add: dependency identity asLowercase.
			(self pinFor: dependency identity)
				ifNotNil: [ :pin | 
					(self pin: pin satisfies: dependency)
						ifFalse: [ ^ false ] ]
				ifNil: [ ^ false ] ].
	^ (self pins
		anySatisfy: [ :pin | pin isTransitive not and: [ (identities includes: pin identity asLowercase) not ] ]) not

]

{ #category : 'private' }
RwResolvedDependencies >> pin: aRwDependencyPin satisfies: aRwProjectDependency [

	aRwProjectDependency localPath
		ifNotNil: [ :path | ^ aRwDependencyPin isLocal and: [ aRwDependencyPin localPath = path ] ].
	(aRwDependencyPin isLocal or: [ aRwDependencyPin url ~= aRwProjectDependency url ])
		ifTrue: [ ^ false ].
	aRwProjectDependency requirement
		ifNotNil: [ :requirement | 
			^ aRwDependencyPin version notNil
				and: [ requirement allows: aRwDependencyPin version asRwSemanticVersionNumber ] ].
	aRwProjectDependency commit
		ifNotNil: [ :commit | ^ aRwDependencyPin commit = commit ].
	^ aRwDependencyPin branch = aRwProjectDependency branch

]

{ #category : 'accessing' }
RwResolvedDependencies >> pinFor: identity [
	"Answer the pin for the dependency with the given identity (compared without regard to case), or nil"

	| lowercase |
	lowercase := identity asLowercase.
	^ pins detect: [ :each | each identity asLowercase = lowercase ] ifNone: [ nil ]

]

{ #category : 'accessing' }
RwResolvedDependencies >> pins [
	"Answer the pins, sorted by identity"

	^ pins asSortedCollection: [ :a :b | a identity asLowercase <= b identity asLowercase ]

]

{ #category : 'ston' }
RwResolvedDependencies >> stonOn: stonWriter [

	stonWriter
		writeObject: self
		streamMap: [ :dictionary | dictionary at: #pins put: (self pins collect: [ :each | each asSpec ]) asArray ]

]

{ #category : 'exporting' }
RwResolvedDependencies >> writeTo: aFileReference [

	aFileReference asFileReference
		writeStreamDo: [ :fileStream | 
			fileStream truncate.
			STON put: self onStreamPretty: fileStream ]

]

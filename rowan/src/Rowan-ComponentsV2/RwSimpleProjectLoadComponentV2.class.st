Class {
	#name : 'RwSimpleProjectLoadComponentV2',
	#superclass : 'RwAbstractRowanProjectLoadComponentV2',
	#instVars : [
		'projectNames',
		'dependencies'
	],
	#category : 'Rowan-ComponentsV2'
}

{ #category : 'validation' }
RwSimpleProjectLoadComponentV2 >> _validatedPackageNames [
	"answer the validated set of package names"

	^ self packageNames asSet
]

{ #category : 'comparing' }
RwSimpleProjectLoadComponentV2 >> = aRwSimpleProjectLoadComponentV2 [
	^ super = aRwSimpleProjectLoadComponentV2
		and: [ 
			self projectNames = aRwSimpleProjectLoadComponentV2 projectNames
				and: [ self dependencies = aRwSimpleProjectLoadComponentV2 dependencies ] ]
]

{ #category : 'visiting' }
RwSimpleProjectLoadComponentV2 >> acceptNestedVisitor: aVisitor [

	^ self acceptVisitor: aVisitor
]

{ #category : 'visiting' }
RwSimpleProjectLoadComponentV2 >> acceptVisitor: aVisitor [
	^ aVisitor visitComponent: self
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> addProjectNamed: aProjectName [
	self projectNames add: aProjectName.
	projectNames := projectNames asSet asArray sort
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> conditionalPropertyMatchers [
	| conditionalPropertyMatchers |
	conditionalPropertyMatchers := Dictionary new
		at: {(self _platformPatternMatcherFor: self condition)} put: {};
		yourself.
	^ conditionalPropertyMatchers
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> dependencies [
	"The dependencies the receiver uses, an Array of Strings 'Identity' or 'Identity/ComponentName'; empty if none"

	^ dependencies isNil
		ifTrue: [ #() ]
		ifFalse: [ dependencies copy ]
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> dependencies: anArrayOfStrings [
	"Each string must be valid for RwComponentDependencyReference class >> fromString:. Nothing is written to disk for an empty collection."

	anArrayOfStrings do: [ :each | RwComponentDependencyReference fromString: each ].
	dependencies := anArrayOfStrings isEmpty
		ifTrue: [ nil ]
		ifFalse: [ anArrayOfStrings asArray copy ]
]

{ #category : 'comparing' }
RwSimpleProjectLoadComponentV2 >> hash [
	| hashValue |
	hashValue := super hash bitXor: self projectNames hash.
	"only when present, so that a component without dependencies hashes as it always did (Sets of components iterate in hash order)"
	^ dependencies isNil
		ifTrue: [ hashValue ]
		ifFalse: [ hashValue bitXor: dependencies hash ]
]

{ #category : 'initialization' }
RwSimpleProjectLoadComponentV2 >> initialize [
	super initialize.
	projectNames := {}
]

{ #category : 'ston' }
RwSimpleProjectLoadComponentV2 >> instVarNamesInOrderForSton [
	^ #(#'name' #'projectName' #'condition' #'preloadDoitName' #'postloadDoitName' #'projectNames' #'dependencies' #'componentNames' #'packageNames' #'conditionalPackageMapSpecs' #'comment')
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> label [
	^ self basename , ' [' , self condition , ']'
]

{ #category : 'copying' }
RwSimpleProjectLoadComponentV2 >> postCopy [
	super postCopy.
	projectNames := projectNames copy.
	dependencies := dependencies copy.
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> projectNames [
	^projectNames
]

{ #category : 'accessing' }
RwSimpleProjectLoadComponentV2 >> removeProjectNamed: aProjectName [
	self projectNames remove: aProjectName ifAbsent: [  ]
]

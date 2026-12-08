"
One entry of the #dependencies of a component: the dependency the component uses, as 'Identity' or 'Identity/ComponentName'.

The identity is that of one of the project's dependencies (see RwProjectDependency), compared without regard to case. The component name, when given, names the component of the dependency to load; when it is nil the defaults of the dependency apply.
"
Class {
	#name : 'RwComponentDependencyReference',
	#superclass : 'Object',
	#instVars : [
		'identity',
		'componentName'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwComponentDependencyReference class >> fromString: aString [
	"Answer the reference described by aString, 'Identity' or 'Identity/ComponentName'. Signal an Error if it is not valid."

	| slash theIdentity theComponentName |
	slash := aString indexOf: $/.
	slash = 0
		ifTrue: [ 
			theIdentity := aString.
			theComponentName := nil ]
		ifFalse: [ 
			theIdentity := aString copyFrom: 1 to: slash - 1.
			theComponentName := aString copyFrom: slash + 1 to: aString size ].
	(theIdentity isEmpty or: [ theComponentName notNil and: [ theComponentName isEmpty ] ])
		ifTrue: [ self error: 'Invalid dependency reference ' , aString printString , ', expected ''Identity'' or ''Identity/ComponentName''' ].
	^ self new
		setIdentity: theIdentity componentName: theComponentName;
		yourself

]

{ #category : 'comparing' }
RwComponentDependencyReference >> = anObject [

	^ (anObject isKindOf: RwComponentDependencyReference)
		and: [ self identity = anObject identity and: [ self componentName = anObject componentName ] ]

]

{ #category : 'converting' }
RwComponentDependencyReference >> asString [
	"The form written to a component: 'Identity' or 'Identity/ComponentName'"

	^ componentName isNil
		ifTrue: [ identity ]
		ifFalse: [ identity , '/' , componentName ]

]

{ #category : 'accessing' }
RwComponentDependencyReference >> componentName [
	"The name of the component of the dependency to load, or nil for the dependency's defaults"

	^ componentName

]

{ #category : 'comparing' }
RwComponentDependencyReference >> hash [

	^ identity hash bitXor: componentName hash

]

{ #category : 'accessing' }
RwComponentDependencyReference >> identity [
	"The identity of the dependency, as written in the component"

	^ identity

]

{ #category : 'printing' }
RwComponentDependencyReference >> printOn: aStream [

	aStream nextPutAll: 'RwComponentDependencyReference('; nextPutAll: self asString; nextPut: $)

]

{ #category : 'private' }
RwComponentDependencyReference >> setIdentity: anIdentity componentName: aComponentNameOrNil [

	identity := anIdentity.
	componentName := aComponentNameOrNil

]

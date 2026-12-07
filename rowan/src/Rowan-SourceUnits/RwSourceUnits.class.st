"
I make source modules, their segments, and source registries, for a loader that cannot name Rowan's classes itself: one whose user's symbol list does not include the dictionary they live in. It reaches me as `Rowan sourceUnits`.
"
Class {
	#name : 'RwSourceUnits',
	#superclass : 'Object',
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceUnits class >> moduleNamed: aString segments: aCollection [
	^ RwSourceModule named: aString segments: aCollection
]

{ #category : 'instance creation' }
RwSourceUnits class >> registryOn: anEmptyDictionary [
	^ RwSourceRegistry on: anEmptyDictionary
]

{ #category : 'instance creation' }
RwSourceUnits class >> segmentKind: aSymbol name: aStringOrNil parts: aCollection [
	^ RwSourceSegment kind: aSymbol name: aStringOrNil parts: aCollection
]

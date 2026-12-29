"
I make source modules, their segments, and source registries, for a loader that cannot name Rowan's classes itself: one whose user's symbol list does not include the dictionary they live in. It reaches me as `Rowan sourceUnits`.
"
Class {
	#name : 'RwSourceUnits',
	#superclass : 'Object',
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceUnits class >> loadOf: aSourceModule dependencies: moduleNames artifact: anObject [
	"A load for a registry to record with others as one set (RwSourceRegistry >> recordLoads:)"

	^ RwLoadedSourceModule for: aSourceModule dependencies: moduleNames artifact: anObject
]

{ #category : 'instance creation' }
RwSourceUnits class >> loadOf: aSourceModule dependencies: dependencyNames references: referenceNames artifact: anObject [
	"A load, with the names of the modules it refers to, for a registry to record with others as one set (RwSourceRegistry >> recordLoads:)"

	^ RwLoadedSourceModule
		for: aSourceModule
		dependencies: dependencyNames
		references: referenceNames
		artifact: anObject
]

{ #category : 'instance creation' }
RwSourceUnits class >> moduleNamed: aString segments: aCollection [
	^ RwSourceModule named: aString segments: aCollection
]

{ #category : 'instance creation' }
RwSourceUnits class >> registryOn: anEmptyDictionary [
	^ RwSourceRegistry on: anEmptyDictionary
]

{ #category : 'instance creation' }
RwSourceUnits class >> segmentKind: aSymbol name: aStringOrNil fingerprint: aString children: aCollection [
	^ RwSourceSegment
		kind: aSymbol
		name: aStringOrNil
		fingerprint: aString
		children: aCollection
]

{ #category : 'instance creation' }
RwSourceUnits class >> segmentKind: aSymbol name: aStringOrNil parts: aCollection [
	^ RwSourceSegment kind: aSymbol name: aStringOrNil parts: aCollection
]

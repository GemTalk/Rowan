"
I am a source module as it was loaded, and whether it has changed in the image since.

Dirty means the image no longer matches what was loaded, because code was changed some other way than by loading a file: typed into a session, say. Loading the module again makes me clean.
"
Class {
	#name : 'RwLoadedSourceModule',
	#superclass : 'Object',
	#instVars : [
		'module',
		'isDirty'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwLoadedSourceModule class >> for: aSourceModule [
	^ self basicNew
		_module: aSourceModule;
		yourself
]

{ #category : 'private' }
RwLoadedSourceModule >> _module: aSourceModule [
	module := aSourceModule.
	isDirty := false
]

{ #category : 'testing' }
RwLoadedSourceModule >> isDirty [
	^ isDirty == true
]

{ #category : 'dirty' }
RwLoadedSourceModule >> markDirty [
	isDirty := true
]

{ #category : 'accessing' }
RwLoadedSourceModule >> module [
	"The module as it was loaded"

	^ module
]

{ #category : 'accessing' }
RwLoadedSourceModule >> name [
	^ module name
]

{ #category : 'printing' }
RwLoadedSourceModule >> printOn: aStream [
	aStream
		nextPutAll: self class name;
		nextPutAll: '(';
		nextPutAll: self name.
	self isDirty ifTrue: [ aStream nextPutAll: ', dirty' ].
	aStream nextPutAll: ')'
]

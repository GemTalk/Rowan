"
I am one difference between two versions of a source module: a segment added, removed, or changed, named by its path from the top of the module (Policy.renew, statement 3, and RETRIES#2 for the second of two siblings named RETRIES).

A changed segment with nested segments is changed only when its own text is; changes to what is nested in it are their own changes.
"
Class {
	#name : 'RwSourceChange',
	#superclass : 'Object',
	#instVars : [
		'kind',
		'qualifiedName',
		'oldText',
		'newText'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceChange class >> kind: aSymbol qualifiedName: aString oldText: oldStringOrNil newText: newStringOrNil [
	^ self basicNew
		_kind: aSymbol
			qualifiedName: aString
			oldText: oldStringOrNil
			newText: newStringOrNil;
		yourself
]

{ #category : 'private' }
RwSourceChange >> _kind: aSymbol qualifiedName: aString oldText: oldStringOrNil newText: newStringOrNil [
	kind := aSymbol.
	qualifiedName := aString.
	oldText := oldStringOrNil.
	newText := newStringOrNil
]

{ #category : 'testing' }
RwSourceChange >> isAddition [
	^ kind == #'added'
]

{ #category : 'testing' }
RwSourceChange >> isChange [
	^ kind == #'changed'
]

{ #category : 'testing' }
RwSourceChange >> isRemoval [
	^ kind == #'removed'
]

{ #category : 'accessing' }
RwSourceChange >> kind [
	^ kind
]

{ #category : 'accessing' }
RwSourceChange >> newText [
	"The segment's text after; nil for a removal, and for a segment kept without its text"

	^ newText
]

{ #category : 'accessing' }
RwSourceChange >> oldText [
	"The segment's text before; nil for an addition, and for a segment kept without its text"

	^ oldText
]

{ #category : 'printing' }
RwSourceChange >> printOn: aStream [
	aStream
		nextPutAll: kind;
		space;
		nextPutAll: qualifiedName
]

{ #category : 'accessing' }
RwSourceChange >> qualifiedName [
	^ qualifiedName
]

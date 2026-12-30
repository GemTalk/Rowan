"
I am one difference between two versions of a source module: a segment added, removed, or changed, named by its path from the top of the module (Policy.renew, statement 3, and RETRIES#2 for the second of two siblings named RETRIES).

A changed segment with nested segments is changed only when its own text is; changes to what is nested in it are their own changes.

I also say what kind of segment I am a change of (#method, #class, whatever the format that read the module calls it), so a tool can tell a changed method from a changed class definition without reading either text: the kind of the segment after the change, or before it for a removal. It is nil when nobody can say: an edit in the image of a definition the module did not have.
"
Class {
	#name : 'RwSourceChange',
	#superclass : 'Object',
	#instVars : [
		'kind',
		'qualifiedName',
		'segmentKind',
		'oldText',
		'newText'
	],
	#category : 'Rowan-SourceUnits'
}

{ #category : 'instance creation' }
RwSourceChange class >> kind: aSymbol qualifiedName: aString oldText: oldStringOrNil newText: newStringOrNil [
	^ self
		kind: aSymbol
		qualifiedName: aString
		segmentKind: nil
		oldText: oldStringOrNil
		newText: newStringOrNil
]

{ #category : 'instance creation' }
RwSourceChange class >> kind: aSymbol qualifiedName: aString segmentKind: aKindOrNil oldText: oldStringOrNil newText: newStringOrNil [
	^ self basicNew
		_kind: aSymbol
			qualifiedName: aString
			segmentKind: aKindOrNil
			oldText: oldStringOrNil
			newText: newStringOrNil;
		yourself
]

{ #category : 'private' }
RwSourceChange >> _kind: aSymbol qualifiedName: aString segmentKind: aKindOrNil oldText: oldStringOrNil newText: newStringOrNil [
	kind := aSymbol.
	qualifiedName := aString.
	segmentKind := aKindOrNil.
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

{ #category : 'accessing' }
RwSourceChange >> segmentKind [
	"The kind of the segment changed (RwSourceSegment >> kind): as it is after the change, or as it was for a removal. nil when that is not known."

	^ segmentKind
]

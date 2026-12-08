"
The key under which the added and the removed methods of a modification are matched, to find the methods that moved between packages: the name of the class or trait, whether the method is on the class side, and the selector.

Each part goes into the hash, so the many methods of one class spread over a Dictionary instead of all colliding in one bucket.
"
Class {
	#name : 'RwMethodMoveKey',
	#superclass : 'Object',
	#instVars : [
		'className',
		'isMeta',
		'selector'
	],
	#category : 'Rowan-Core'
}

{ #category : 'instance creation' }
RwMethodMoveKey class >> className: aClassName isMeta: aBoolean selector: aSelector [

	^ self new _className: aClassName isMeta: aBoolean selector: aSelector
]

{ #category : 'private' }
RwMethodMoveKey >> _className: aClassName isMeta: aBoolean selector: aSelector [

	className := aClassName.
	isMeta := aBoolean.
	selector := aSelector
]

{ #category : 'comparing' }
RwMethodMoveKey >> = anObject [

	^ self class == anObject class
		and: [
			className = anObject className
				and: [
					isMeta = anObject isMeta and: [ selector = anObject selector ] ] ]
]

{ #category : 'accessing' }
RwMethodMoveKey >> className [

	^ className
]

{ #category : 'comparing' }
RwMethodMoveKey >> hash [

	^ ((className hash * 31) bitXor: selector hash) * 2
		+
			(isMeta
				ifTrue: [ 1 ]
				ifFalse: [ 0 ])
]

{ #category : 'accessing' }
RwMethodMoveKey >> isMeta [

	^ isMeta
]

{ #category : 'accessing' }
RwMethodMoveKey >> selector [

	^ selector
]

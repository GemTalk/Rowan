"
Tests of RwMethodMoveKey, the key under which the added and the removed methods of a load are matched to find the methods that moved between packages.
"
Class {
	#name : 'RwMethodMoveKeyTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Core'
}

{ #category : 'private' }
RwMethodMoveKeyTest >> _keyClassNamed: className isMeta: isMeta environmentId: envId selector: selector [

	^ RwMethodMoveKey
		className: className
		isMeta: isMeta
		environmentId: envId
		selector: selector
]

{ #category : 'tests' }
RwMethodMoveKeyTest >> testKeysOfOneMethodAreEqual [

	| key otherKey |
	key := self _keyClassNamed: 'Foo' isMeta: true environmentId: 1 selector: #'bar'.
	otherKey := self _keyClassNamed: 'Foo' copy isMeta: true environmentId: 1 selector: #'bar'.
	self
		assert: key equals: otherKey;
		assert: key hash equals: otherKey hash
]

{ #category : 'tests' }
RwMethodMoveKeyTest >> testKeysOfOtherMethodsOfOneClassDifferAndHashApart [
	"the keys of the methods of one class differ, in equality and in hash, for another selector,
		another side or another method environment"

	| key |
	key := self _keyClassNamed: 'Foo' isMeta: false environmentId: 0 selector: #'bar'.
	{(self _keyClassNamed: 'Foo' isMeta: false environmentId: 0 selector: #'baz').
	(self _keyClassNamed: 'Foo' isMeta: true environmentId: 0 selector: #'bar').
	(self _keyClassNamed: 'Foo' isMeta: false environmentId: 1 selector: #'bar').
	(self _keyClassNamed: 'Fop' isMeta: false environmentId: 0 selector: #'bar')}
		do: [ :otherKey |
			self
				deny: key = otherKey;
				deny: otherKey = key;
				deny: key hash = otherKey hash ]
]

{ #category : 'tests' }
RwMethodMoveKeyTest >> testKeysOfThousandsOfMethodsOfOneClassHashApart [

	| hashes |
	hashes := Set new.
	#(true false)
		do: [ :isMeta |
			#(0 1)
				do: [ :envId |
					1 to: 1000 do: [ :i |
						hashes
							add:
								(self
									_keyClassNamed: 'Foo'
									isMeta: isMeta
									environmentId: envId
									selector: ('m' , i printString) asSymbol) hash ] ] ].
	self assert: hashes size equals: 4000
]

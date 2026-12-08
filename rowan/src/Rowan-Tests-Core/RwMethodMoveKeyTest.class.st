"
Tests of RwMethodMoveKey, the key under which the added and the removed methods of a load are matched to find the methods that moved between packages.
"
Class {
	#name : 'RwMethodMoveKeyTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Core'
}

{ #category : 'private' }
RwMethodMoveKeyTest >> _keyClassNamed: className isMeta: isMeta selector: selector [

	^ RwMethodMoveKey className: className isMeta: isMeta selector: selector
]

{ #category : 'tests' }
RwMethodMoveKeyTest >> testKeysOfOneMethodAreEqual [

	| key otherKey |
	key := self _keyClassNamed: 'Foo' isMeta: true selector: #'bar'.
	otherKey := self _keyClassNamed: 'Foo' copy isMeta: true selector: #'bar'.
	self
		assert: key equals: otherKey;
		assert: key hash equals: otherKey hash
]

{ #category : 'tests' }
RwMethodMoveKeyTest >> testKeysOfOtherMethodsOfOneClassDifferAndHashApart [
	"the keys of the methods of one class differ, in equality and in hash, for another selector
		or another side, and from the key of a method of another class"

	| key |
	key := self _keyClassNamed: 'Foo' isMeta: false selector: #'bar'.
	{(self _keyClassNamed: 'Foo' isMeta: false selector: #'baz').
	(self _keyClassNamed: 'Foo' isMeta: true selector: #'bar').
	(self _keyClassNamed: 'Fop' isMeta: false selector: #'bar')}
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
			1 to: 1000 do: [ :i |
				hashes
					add:
						(self
							_keyClassNamed: 'Foo'
							isMeta: isMeta
							selector: ('m' , i printString) asSymbol) hash ] ].
	self assert: hashes size equals: 2000
]

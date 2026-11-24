"
Source modules and the registry that records them, exercised through RwToySourceFormat so no real language is involved.
"
Class {
	#name : 'RwSourceRegistryTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwSourceRegistryTest >> _lines: anArray [
	| stream |
	stream := WriteStream on: String new.
	anArray
		do: [ :line |
			stream
				nextPutAll: line;
				nextPut: Character lf ].
	^ stream contents
]

{ #category : 'private' }
RwSourceRegistryTest >> _module: aString [
	^ RwToySourceFormat moduleNamed: 'policies' from: aString
]

{ #category : 'private' }
RwSourceRegistryTest >> _policies [
	^ self
		_lines:
			#('# Policies, and what they cost'
			'import pricing'
			''
			'RATE = 3'
			''
			'# the yearly price'
			'def price'
			'  return RATE * 12'
			''
			'class Policy'
			'  kind = ''monthly'''
			'  def renew'
			'    return price()'
			'  def cancel'
			'    return None')
]

{ #category : 'private' }
RwSourceRegistryTest >> _qualifiedNamesOf: changes [
	^ (changes collect: [ :change | change kind asString , ' ' , change qualifiedName ]) asArray
]

{ #category : 'private' }
RwSourceRegistryTest >> _replace: old with: new in: aString [
	| index |
	index := aString indexOfSubCollection: old.
	self assert: index > 0.
	^ (aString copyFrom: 1 to: index - 1) , new
		, (aString copyFrom: index + old size to: aString size)
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAClassHeaderChangeIsAChangeToTheClassAlone [
	| registry edited |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	edited := self _replace: 'kind = ''monthly''' with: 'kind = ''yearly''' in: self _policies.

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _module: edited)))
		equals: #('changed Policy')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAddedAndRemovedSegmentsAreNamed [
	| registry edited |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	edited := self
		_replace: (self _lines: #('  def cancel' '    return None'))
		with: (self _lines: #('  def lapse' '    return None'))
		in: self _policies.

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _module: edited)))
		equals: #('added Policy.lapse' 'removed Policy.cancel')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleIsDirtyUntilItIsLoadedAgain [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markDirty: 'policies'.
	self assert: (registry dirtyModules collect: [ :loaded | loaded name ]) asArray equals: #('policies').

	registry recordLoad: (self _module: self _policies).
	self assert: registry dirtyModules isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleNotLoadedWouldBeAddedWhole [
	| registry |
	registry := RwSourceRegistry new.

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _module: self _policies)))
		equals: #('added statement 1' 'added statement 2' 'added price' 'added Policy')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleWrittenFromItsSegmentsIsTheFileItWasReadFrom [
	| withoutFinalNewline |
	withoutFinalNewline := self _policies copyFrom: 1 to: self _policies size - 1.

	self assert: (self _module: self _policies) fullText equals: self _policies.
	self assert: (self _module: withoutFinalNewline) fullText equals: withoutFinalNewline.
	self assert: (self _module: '') fullText equals: ''.
	self assert: (self _module: (self _lines: #('# only a comment' ''))) fullText equals: (self _lines: #('# only a comment' ''))
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditedMethodIsTheOnlyChange [
	| registry edited changes |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	edited := self _replace: 'return price()' with: 'return price() + 1' in: self _policies.

	changes := registry changesToLoad: (self _module: edited).

	self assert: (self _qualifiedNamesOf: changes) equals: #('changed Policy.renew').
	self assert: (changes first oldText includesString: 'return price()').
	self assert: (changes first newText includesString: 'return price() + 1')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testARegistryKeepsItsModulesInTheDictionaryItIsGiven [
	| dictionary registry |
	dictionary := RcKeyValueDictionary new.
	registry := RwSourceRegistry on: dictionary.

	registry recordLoad: (self _module: self _policies).

	self assert: (dictionary includesKey: 'policies')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testCommentsAndBlankLinesBelongToTheSegmentTheyPrecede [
	| segments |
	segments := (self _module: self _policies) segments.

	self assert: (segments collect: [ :segment | segment kind ]) asArray equals: #(#'statement' #'statement' #'function' #'class').
	self assert: (segments first fullText includesString: '# Policies').
	self assert: ((segments at: 3) fullText includesString: '# the yearly price').
	self deny: ((segments at: 2) fullText includesString: '# the yearly price')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testForgettingAModuleLeavesItUnloaded [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry forget: 'policies'.

	self assert: registry loadedModules isEmpty.
	self assert: (registry loadedModuleNamed: 'policies' ifAbsent: [ nil ]) isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testLoadingTheSameModuleAgainChangesNothing [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	self assert: (registry changesToLoad: (self _module: self _policies)) isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testMarkingAModuleThatIsNotLoadedDirtyIsRefused [
	self should: [ RwSourceRegistry new markDirty: 'policies' ] raise: Error
]

{ #category : 'tests' }
RwSourceRegistryTest >> testModulesAreFoundByProject [
	| registry shop blog |
	registry := RwSourceRegistry new.
	shop := (self _module: self _policies) projectName: 'shop'; yourself.
	blog := (RwToySourceFormat moduleNamed: 'posts' from: 'x = 1') projectName: 'blog'; yourself.

	registry recordLoad: shop; recordLoad: blog.

	self assert: ((registry modulesInProject: 'shop') collect: [ :loaded | loaded name ]) asArray equals: #('policies')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testRowanMakesSourceUnitsForLoadersThatCannotNameThem [
	| units registry module |
	units := Rowan sourceUnits.

	module := units
		moduleNamed: 'policies'
		segments: {(units segmentKind: #'statement' name: nil parts: #('x = 1'))}.
	registry := units registryOn: Dictionary new.
	registry recordLoad: module.

	self assert: (registry loadedModuleNamed: 'policies' ifAbsent: [ nil ]) module fullText equals: 'x = 1'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testStatementsAreKnownByTheirPositionAmongStatements [
	| registry edited |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	edited := self _replace: 'RATE = 3' with: 'RATE = 4' in: self _policies.

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _module: edited)))
		equals: #('changed statement 2')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTextIsTheSameKindOfStringAsItsSource [
	| narrow wide lambda |
	narrow := self _policies asUnicodeString.
	lambda := Unicode16 new.
	lambda add: (Character codePoint: 955).
	wide := narrow , lambda.

	self assert: (self _module: narrow) fullText class equals: narrow class.
	self assert: (self _module: narrow) segments first ownText class equals: narrow class.
	self assert: (self _module: wide) fullText class equals: Unicode16.
	self assert: (self _module: wide) fullText equals: wide
]

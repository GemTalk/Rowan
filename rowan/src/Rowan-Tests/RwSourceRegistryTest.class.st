"
Source modules and the registry that records them, exercised through RwToySourceFormat so no real language is involved.
"
Class {
	#name : 'RwSourceRegistryTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwSourceRegistryTest >> _doubled: firstText and: secondText [
	"A module that assigns RETRIES twice, and has a property's getter and setter of one name"

	^ RwSourceModule
		named: 'defaults'
		segments:
			{(RwSourceSegment kind: #'assignment' name: 'RETRIES' parts: {firstText}).
			(RwSourceSegment kind: #'assignment' name: 'RETRIES' parts: {secondText}).
			(RwSourceSegment
				kind: #'class'
				name: 'Box'
				parts:
					{'class Box'.
					(RwSourceSegment kind: #'method' name: 'size' parts: #('  get size')).
					(RwSourceSegment kind: #'method' name: 'size' parts: #('  set size'))})}
]

{ #category : 'private' }
RwSourceRegistryTest >> _fingerprinted: aSegment [
	"aSegment, with its text, and a fingerprint on it and on each segment nested in it"

	aSegment children do: [ :each | self _fingerprinted: each ].
	aSegment fingerprint: (self _fingerprintOf: aSegment ownText).
	^ aSegment
]

{ #category : 'private' }
RwSourceRegistryTest >> _fingerprintOf: aString [
	"A stand-in for a loader's hash of a segment's own text"

	^ aString size printString , ':' , aString asString hash printString
]

{ #category : 'private' }
RwSourceRegistryTest >> _generationsIn: aRegistry [
	^ (aRegistry loadedModules collect: [ :loaded | loaded name , ' ' , loaded generation printString ]) asArray
]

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
RwSourceRegistryTest >> _load: aName fingerprint: aString dependencies: moduleNames [
	^ RwLoadedSourceModule for: (self _module: aName fingerprint: aString) dependencies: moduleNames artifact: nil
]

{ #category : 'private' }
RwSourceRegistryTest >> _module: aString [
	^ RwToySourceFormat moduleNamed: 'policies' from: aString
]

{ #category : 'private' }
RwSourceRegistryTest >> _module: aName fingerprint: aString [
	^ (RwSourceModule named: aName segments: #())
		fingerprint: aString;
		yourself
]

{ #category : 'private' }
RwSourceRegistryTest >> _moduleWithFingerprints: aString [
	| module |
	module := self _module: aString.
	module segments do: [ :each | self _fingerprinted: each ].
	^ module
]

{ #category : 'private' }
RwSourceRegistryTest >> _moduleWithoutText: aString [
	^ RwSourceModule
		named: 'policies'
		segments: ((self _module: aString) segments collect: [ :each | self _withoutText: each ])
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

{ #category : 'private' }
RwSourceRegistryTest >> _runtime [
	"A module whose segments are named as Python names them: config, and beside it config.debug and config.timeout, which are not inside config"

	^ RwSourceModule
		named: 'runtime'
		segments:
			{(RwSourceSegment kind: #'variable' name: 'config' parts: #('config = Config()')).
			(RwSourceSegment kind: #'assignment' name: 'config.timeout' parts: #('config.timeout = 30')).
			(RwSourceSegment kind: #'assignment' name: 'config.debug' parts: #('config.debug = False'))}
]

{ #category : 'private' }
RwSourceRegistryTest >> _segmentText: aQualifiedName [
	^ ((self _module: self _policies) segmentNamed: aQualifiedName ifAbsent: [ self error: 'no ' , aQualifiedName ]) fullText
]

{ #category : 'private' }
RwSourceRegistryTest >> _withoutText: aSegment [
	^ RwSourceSegment
		kind: aSegment kind
		name: aSegment name
		fingerprint: (self _fingerprintOf: aSegment ownText)
		children: (aSegment children collect: [ :each | self _withoutText: each ])
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAChangeMadeWithoutAKindSaysNone [
	| change |
	change := RwSourceChange
		kind: #'changed'
		qualifiedName: 'price'
		oldText: 'def price'
		newText: 'def price()'.

	self assert: change segmentKind isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAChangeOfASegmentKeptWithoutTextSaysWhatKindOfSegmentItIs [
	| registry edited changes |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _moduleWithoutText: self _policies).
	edited := self _replace: 'return price()' with: 'return price() + 1' in: self _policies.

	changes := registry changesToLoad: (self _moduleWithFingerprints: edited).

	self assert: (changes collect: [ :change | change segmentKind ]) asArray equals: #(#'method')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAChangeSaysWhatKindOfSegmentItIs [
	| registry edited changes |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	edited := self
		_replace: (self _lines: #('  def cancel' '    return None'))
		with: (self _lines: #('  def lapse' '    return None'))
		in: self _policies.
	edited := self _replace: 'kind = ''monthly''' with: 'kind = ''yearly''' in: edited.
	edited := self _replace: 'return RATE * 12' with: 'return RATE * 13' in: edited.

	changes := registry changesToLoad: (self _module: edited).

	self
		assert: (changes collect: [ :change | change kind asString , ' ' , change qualifiedName , ' ' , change segmentKind ]) asArray
		equals: #('changed price function' 'changed Policy class' 'added Policy.lapse method' 'removed Policy.cancel method')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAChangeToOneOfTwoSiblingsOfOneNameIsAChangeToThatOne [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _doubled: 'RETRIES = 1' and: 'RETRIES = 2').

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _doubled: 'RETRIES = 0' and: 'RETRIES = 2')))
		equals: #('changed RETRIES').
	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _doubled: 'RETRIES = 1' and: 'RETRIES = 3')))
		equals: #('changed RETRIES#2').
	self assert: (registry changesToLoad: (self _doubled: 'RETRIES = 1' and: 'RETRIES = 2')) isEmpty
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
RwSourceRegistryTest >> testAClassHeaderChangeIsAChangeToTheClassAloneWithoutTextToo [
	| registry edited |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _moduleWithoutText: self _policies).
	edited := self _replace: 'kind = ''monthly''' with: 'kind = ''yearly''' in: self _policies.

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _moduleWithFingerprints: edited)))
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
RwSourceRegistryTest >> testADefinitionEditedBackToItsLoadedTextIsNoLongerAnEdit [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'price' in: 'policies' text: 'def price' , (String with: Character lf) , '  return RATE * 13'.
	registry markEdited: 'price' in: 'policies' text: (self _segmentText: 'price').

	self assert: (registry editsIn: 'policies') isEmpty.
	self assert: registry dirtyModules isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testADefinitionIsFoundByItsPath [
	| module |
	module := self _module: self _policies.

	self assert: ((module segmentNamed: 'Policy.renew' ifAbsent: [ nil ]) fullText includesString: 'return price()').
	self assert: ((module segmentNamed: 'statement 2' ifAbsent: [ nil ]) fullText includesString: 'RATE = 3').
	self assert: (module segmentNamed: 'Policy' ifAbsent: [ nil ]) name equals: 'Policy'.
	self assert: (module segmentNamed: 'Policy.lapse' ifAbsent: [ nil ]) isNil.
	self assert: (module segmentNamed: 'Pol' ifAbsent: [ nil ]) isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testADefinitionRemovedInTheImageIsARemoval [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markRemoved: 'Policy.cancel' in: 'policies'.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('removed Policy.cancel').
	self assert: edits first oldText equals: (self _segmentText: 'Policy.cancel').
	self assert: edits first newText isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testADefinitionTheImageAddedAndThenRemovedLeavesNoEdit [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'Policy.lapse' in: 'policies' text: '  def lapse'.
	registry markRemoved: 'Policy.lapse' in: 'policies'.

	self assert: (registry editsIn: 'policies') isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALaterSiblingOfOneNameThatIsGoneIsARemoval [
	| registry both first changes |
	both := self _doubled: 'RETRIES = 1' and: 'RETRIES = 2'.
	first := RwSourceModule named: 'defaults' segments: (both segments copyWithout: (both segments at: 2)).
	registry := RwSourceRegistry new.
	registry recordLoad: both.

	changes := registry changesToLoad: first.

	self assert: (self _qualifiedNamesOf: changes) equals: #('removed RETRIES#2').
	self assert: changes first oldText equals: 'RETRIES = 2'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALoaderKeepsWhatItLikesWithALoad [
	| registry loaded |
	registry := RwSourceRegistry new.
	loaded := registry recordLoad: (self _module: self _policies).

	self assert: (loaded propertyAt: #'goal' ifAbsent: [ #'none' ]) equals: #'none'.
	loaded propertyAt: #'goal' put: #'script'.

	self assert: ((registry loadedModuleNamed: 'policies' ifAbsent: [ nil ]) propertyAt: #'goal' ifAbsent: [ nil ]) equals: #'script'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALoadersArtifactIsKeptWithTheLoad [
	| registry artifact |
	registry := RwSourceRegistry new.
	artifact := Object new.

	registry recordLoad: (self _module: self _policies) artifact: artifact.

	self assert: (registry artifactOf: 'policies') == artifact.
	self assert: (registry loadedModuleNamed: 'policies' ifAbsent: [ nil ]) artifact == artifact
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALoadSetIsRecordedWhenWhatIsLoadedIsWhatWasExpected [
	| registry expected unexpected |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'a' fingerprint: 'a1').
	expected := Dictionary new.
	expected
		at: 'a' put: 'a1';
		at: 'b' put: nil.

	unexpected := registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a2' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #())}
		expecting: expected.

	self assert: unexpected isEmpty.
	self assert: (self _generationsIn: registry) equals: #('a 2' 'b 1')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALoadSetMovesOnlyTheModulesThatDependOnAChange [
	| registry |
	registry := RwSourceRegistry new.
	registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a1' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #()).
			(self _load: 'c' fingerprint: 'c1' dependencies: #())}.

	registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a1' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b2' dependencies: #()).
			(self _load: 'c' fingerprint: 'c1' dependencies: #())}.

	self assert: (self _generationsIn: registry) equals: #('a 2' 'b 2' 'c 1')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testALoadSetThatExpectsNothingIsRecorded [
	| registry |
	registry := RwSourceRegistry new.

	self assert: (registry recordLoads: {(self _load: 'a' fingerprint: 'a1' dependencies: #())} expecting: nil) isEmpty.
	self assert: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleExpectedLoadedThatIsNotIsAnsweredWithNothing [
	| registry expected unexpected |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'a' fingerprint: nil).
	expected := Dictionary new.
	expected
		at: 'a' put: nil;
		at: 'b' put: 'b1'.

	unexpected := registry recordLoads: {(self _load: 'c' fingerprint: 'c1' dependencies: #())} expecting: expected.

	self assert: (unexpected keys asSortedCollection: [ :x :y | x <= y ]) asArray equals: #('a' 'b').
	self assert: (unexpected at: 'b') isNil.
	self assert: (unexpected at: 'a') name equals: 'a'.
	self assert: (registry loadedModuleNamed: 'c' ifAbsent: [ nil ]) isNil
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
RwSourceRegistryTest >> testAModuleIsNotCurrentOnceADependencyHasChanged [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').
	self assert: (registry isCurrent: 'a').

	registry recordLoad: (self _module: 'b' fingerprint: 'b2').

	self deny: (registry isCurrent: 'a').
	self assert: (registry isCurrent: 'b')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleIsNotCurrentUntilItsDependenciesAreLoaded [
	| registry |
	registry := RwSourceRegistry new.

	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').
	self deny: (registry isCurrent: 'a').
	self deny: (registry isCurrent: 'b').

	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	self assert: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleKeptWithoutTextStillSaysWhichDefinitionChanged [
	| registry edited changes |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _moduleWithoutText: self _policies).
	edited := self _replace: 'return price()' with: 'return price() + 1' in: self _policies.

	changes := registry changesToLoad: (self _moduleWithFingerprints: edited).

	self assert: (self _qualifiedNamesOf: changes) equals: #('changed Policy.renew').
	self assert: changes first oldText isNil.
	self assert: (changes first newText includesString: 'return price() + 1').
	self assert: (registry changesToLoad: (self _moduleWithFingerprints: self _policies)) isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleLoadedAgainWithOtherReferencesKeepsItsGeneration [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') references: #('b').

	registry recordLoad: (self _module: 'a' fingerprint: 'a1') references: #('b' 'c').

	self assert: (self _generationsIn: registry) equals: #('a 1').
	self assert: (registry loadedModuleNamed: 'a' ifAbsent: [ nil ]) references equals: #('b' 'c').
	self assert: (registry referrersOf: 'c') size equals: 1
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleLoadedWithOtherDependenciesMoves [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'c' fingerprint: 'c1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('c')) generation equals: 2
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
RwSourceRegistryTest >> testAModulesGenerationMovesOnlyWhenItsFingerprintDoes [
	| registry |
	registry := RwSourceRegistry new.

	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a1')) generation equals: 1.
	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a1')) generation equals: 1.
	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a2')) generation equals: 2.
	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a2')) generation equals: 2
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleThatRefersToAnotherStaysCurrentWhenTheOtherIsLoadedAgain [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') references: #('b').

	registry recordLoad: (self _module: 'b' fingerprint: 'b2').

	self assert: (registry isCurrent: 'a').
	self assert: (self _generationsIn: registry) equals: #('a 1' 'b 2').
	self assert: (registry loadedModuleNamed: 'a' ifAbsent: [ nil ]) references equals: #('b').
	self assert: ((registry referrersOf: 'b') collect: [ :loaded | loaded name ]) asArray equals: #('a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleWhoseDependencyWasForgottenIsNotCurrentUntilItIsLoadedAgain [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	registry forget: 'b'.
	self deny: (registry isCurrent: 'a').
	registry recordLoad: (self _module: 'b' fingerprint: 'another b').
	self deny: (registry isCurrent: 'a').

	self assert: (registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b')) generation equals: 2.
	self assert: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAModuleWithNoFingerprintMovesAtEveryLoad [
	| registry |
	registry := RwSourceRegistry new.

	self assert: (registry recordLoad: (self _module: 'a' fingerprint: nil)) generation equals: 1.
	self assert: (registry recordLoad: (self _module: 'a' fingerprint: nil)) generation equals: 2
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
RwSourceRegistryTest >> testAnEditInTheImageSaysWhatKindOfSegmentItIs [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'price' in: 'policies' text: 'def price' , (String with: Character lf) , '  return RATE * 13'.
	registry markRemoved: 'Policy.cancel' in: 'policies'.
	registry markEdited: 'Policy.lapse' in: 'policies' text: '  def lapse'.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('changed price' 'removed Policy.cancel' 'added Policy.lapse').
	self assert: (edits collect: [ :change | change segmentKind ]) asArray equals: {#'function'. #'method'. nil}
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditIsComparedAsTextWhateverKindOfStringItIs [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'price' in: 'policies' text: (self _segmentText: 'price') asUnicodeString.

	self assert: (registry editsIn: 'policies') isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditOfADefinitionLoadedWithoutItsTextIsAChangeWithNoOldText [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _moduleWithoutText: self _policies).

	registry markEdited: 'price' in: 'policies' text: (self _segmentText: 'price').
	registry markEdited: 'Policy.renew' in: 'policies' text: nil.
	registry markRemoved: 'Policy.cancel' in: 'policies'.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('changed price' 'changed Policy.renew' 'removed Policy.cancel').
	edits do: [ :change | self assert: change oldText isNil ]
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditOfADefinitionTheModuleDoesNotHaveIsAnAddition [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'Policy.lapse' in: 'policies' text: '  def lapse'.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('added Policy.lapse').
	self assert: edits first oldText isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditOfADefinitionWhoseNameHoldsADotIsAChangeNotAnAddition [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: self _runtime.

	registry markEdited: 'config.timeout' in: 'runtime' text: 'config.timeout = 60'.

	edits := registry editsIn: 'runtime'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('changed config.timeout').
	self assert: edits first oldText equals: 'config.timeout = 30'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testAnEditWhoseTextIsUnknownIsStillAChange [
	| registry edits |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).

	registry markEdited: 'price' in: 'policies' text: nil.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('changed price').
	self assert: edits first newText isNil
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
RwSourceRegistryTest >> testASegmentKeptWithoutItsTextAnswersNoText [
	| module policy |
	module := self _moduleWithoutText: self _policies.
	policy := module segmentNamed: 'Policy' ifAbsent: [ nil ].

	self deny: policy hasText.
	self assert: policy ownText isNil.
	self assert: policy fullText isNil.
	self assert: policy fingerprint notNil.
	self assert: (policy children collect: [ :each | each name ]) asArray equals: #('renew' 'cancel').
	self assert: (module segmentNamed: 'Policy.renew' ifAbsent: [ nil ]) kind equals: #'method'.
	self assert: module fullText isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASegmentNamedWithADotIsFoundBeforeOneNestedUnderItsFirstPart [
	| nested module |
	nested := RwSourceSegment
		kind: #'class'
		name: 'config'
		parts:
			{'class config:'.
			(RwSourceSegment kind: #'method' name: 'debug' parts: #('  debug inside config')).
			(RwSourceSegment kind: #'method' name: 'reload' parts: #('  reload inside config'))}.
	module := RwSourceModule
		named: 'runtime'
		segments:
			{nested.
			(RwSourceSegment kind: #'function' name: 'config.debug' parts: #('debug beside config'))}.

	self assert: (module segmentNamed: 'config.debug' ifAbsent: [ nil ]) fullText equals: 'debug beside config'.
	self assert: (module segmentNamed: 'config.reload' ifAbsent: [ nil ]) fullText equals: '  reload inside config'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASegmentNestedUnderANameThatHoldsADotIsFoundByItsPath [
	| module |
	module := RwSourceModule
		named: 'runtime'
		segments:
			{(RwSourceSegment kind: #'variable' name: 'app' parts: #('app = App()')).
			(RwSourceSegment
				kind: #'class'
				name: 'app.Router'
				parts:
					{'app.Router = Router'.
					(RwSourceSegment kind: #'method' name: 'route' parts: #('  route'))})}.

	self assert: (module segmentNamed: 'app.Router.route' ifAbsent: [ nil ]) fullText equals: '  route'.
	self assert: (module segmentNamed: 'app.Router.use' ifAbsent: [ nil ]) isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASegmentWhoseNameHoldsADotIsFoundBesideOneNamedByItsFirstPart [
	| module |
	module := self _runtime.

	self assert: (module segmentNamed: 'config.debug' ifAbsent: [ nil ]) fullText equals: 'config.debug = False'.
	self assert: (module segmentNamed: 'config' ifAbsent: [ nil ]) fullText equals: 'config = Config()'.
	self assert: (module segmentNamed: 'config.reload' ifAbsent: [ nil ]) isNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASegmentWithItsTextAndAFingerprintStillAnswersItsText [
	| module |
	module := self _moduleWithFingerprints: self _policies.

	self assert: module fullText equals: self _policies.
	self assert: (module segmentNamed: 'price' ifAbsent: [ nil ]) hasText.
	self assert: (module segmentNamed: 'price' ifAbsent: [ nil ]) fingerprint notNil
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASegmentWithNoFingerprintCannotBeSaidToMatchOneKeptWithoutText [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _moduleWithoutText: self _policies).

	self
		assert: (self _qualifiedNamesOf: (registry changesToLoad: (self _module: self _policies)))
		equals: #('changed statement 1' 'changed statement 2' 'changed price' 'changed Policy' 'changed Policy.renew' 'changed Policy.cancel')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testASiblingNamedLikeACountedKeyKeepsItsOwnKey [
	| module |
	module := RwSourceModule
		named: 'keys'
		segments:
			{(RwSourceSegment kind: #'variable' name: 'x' parts: #('first x')).
			(RwSourceSegment kind: #'variable' name: 'x#2' parts: #('named x#2')).
			(RwSourceSegment kind: #'variable' name: 'x' parts: #('second x'))}.

	self assert: (module segmentNamed: 'x#2' ifAbsent: [ nil ]) fullText equals: 'named x#2'.
	self assert: (module segmentNamed: 'x#3' ifAbsent: [ nil ]) fullText equals: 'second x'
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
RwSourceRegistryTest >> testEditsInTheImageNameEachDefinitionOnce [
	| registry edits renewed |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	renewed := self _replace: 'return price()' with: 'return price() + 1' in: (self _segmentText: 'Policy.renew').

	registry markEdited: 'Policy.renew' in: 'policies' text: 'first try'.
	registry markEdited: 'price' in: 'policies' text: nil.
	registry markEdited: 'Policy.renew' in: 'policies' text: renewed.

	edits := registry editsIn: 'policies'.
	self assert: (self _qualifiedNamesOf: edits) equals: #('changed price' 'changed Policy.renew').
	self assert: edits last oldText equals: (self _segmentText: 'Policy.renew').
	self assert: edits last newText equals: renewed.
	self assert: (registry dirtyModules collect: [ :loaded | loaded name ]) asArray equals: #('policies')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testEditsOfAModuleThatIsNotLoadedAreRefused [
	| registry |
	registry := RwSourceRegistry new.

	self should: [ registry markEdited: 'price' in: 'policies' text: 'x' ] raise: Error.
	self should: [ registry markRemoved: 'price' in: 'policies' ] raise: Error.
	self should: [ registry editsIn: 'policies' ] raise: Error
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
RwSourceRegistryTest >> testLoadingAModuleAgainAfterADependencyChangedMovesItsGeneration [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'c' fingerprint: 'c1').
	registry recordLoad: (self _module: 'b' fingerprint: 'b1') dependencies: #('c').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	registry recordLoad: (self _module: 'c' fingerprint: 'c2').
	self assert: (registry isCurrent: 'a').
	registry recordLoad: (self _module: 'b' fingerprint: 'b1') dependencies: #('c').

	self assert: (self _generationsIn: registry) equals: #('a 1' 'b 2' 'c 2').
	self assert: (registry isCurrent: 'b').
	self deny: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testLoadingAModuleAgainForgetsItsEdits [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies).
	registry markEdited: 'price' in: 'policies' text: nil.

	registry recordLoad: (self _module: self _policies).

	self assert: (registry editsIn: 'policies') isEmpty.
	self assert: registry dirtyModules isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testLoadingAModuleAgainOverUnchangedDependenciesLeavesItsGeneration [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	self assert: (self _generationsIn: registry) equals: #('a 1' 'b 1').
	self assert: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testLoadingAModuleAgainReplacesItsArtifact [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: self _policies) artifact: Object new.

	registry recordLoad: (self _module: self _policies).

	self assert: (registry artifactOf: 'policies') isNil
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
RwSourceRegistryTest >> testModulesInACycleRecordedTogetherMoveOnceAndStayCurrent [
	| registry |
	registry := RwSourceRegistry new.
	registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a1' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #('c')).
			(self _load: 'c' fingerprint: 'c1' dependencies: #('a'))}.
	self assert: (self _generationsIn: registry) equals: #('a 1' 'b 1' 'c 1').

	registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a2' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #('c')).
			(self _load: 'c' fingerprint: 'c1' dependencies: #('a'))}.
	self assert: (self _generationsIn: registry) equals: #('a 2' 'b 2' 'c 2').
	self assert: ((registry isCurrent: 'a') and: [ (registry isCurrent: 'b') and: [ registry isCurrent: 'c' ] ]).

	registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a2' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #('c')).
			(self _load: 'c' fingerprint: 'c1' dependencies: #('a'))}.
	self assert: (self _generationsIn: registry) equals: #('a 2' 'b 2' 'c 2')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testNoneOfALoadSetIsRecordedWhenAnotherLoadGotThereFirst [
	| registry winner expected unexpected |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'a' fingerprint: 'a1').
	winner := registry recordLoad: (self _module: 'b' fingerprint: 'the winner''s b').
	expected := Dictionary new.
	expected
		at: 'a' put: 'a1';
		at: 'b' put: nil.

	unexpected := registry
		recordLoads:
			{(self _load: 'a' fingerprint: 'a2' dependencies: #('b')).
			(self _load: 'b' fingerprint: 'b1' dependencies: #())}
		expecting: expected.

	self assert: unexpected keys asArray equals: #('b').
	self assert: (unexpected at: 'b') == winner.
	self assert: (registry loadedModuleNamed: 'a' ifAbsent: [ nil ]) module fingerprint equals: 'a1'.
	self assert: (registry loadedModuleNamed: 'b' ifAbsent: [ nil ]) == winner
]

{ #category : 'tests' }
RwSourceRegistryTest >> testReferencesAreKeptThroughForgettingTheModuleTheyName [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'b' fingerprint: 'b1').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') references: #('b').

	registry forget: 'b'.

	self assert: (registry isCurrent: 'a').
	self assert: ((registry referrersOf: 'b') collect: [ :loaded | loaded name ]) asArray equals: #('a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testRowanMakesLoadsForLoadersThatCannotNameThem [
	| units registry artifact |
	units := Rowan sourceUnits.
	registry := units registryOn: Dictionary new.
	artifact := Object new.

	registry
		recordLoads:
			{(units loadOf: (self _module: 'a' fingerprint: 'a1') dependencies: #('b') artifact: artifact).
			(units loadOf: (self _module: 'b' fingerprint: 'b1') dependencies: #('a') artifact: nil)}.

	self assert: (registry artifactOf: 'a') == artifact.
	self assert: (registry isCurrent: 'b')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testRowanMakesLoadsWithReferencesForLoadersThatCannotNameThem [
	| units registry |
	units := Rowan sourceUnits.
	registry := units registryOn: Dictionary new.

	registry
		recordLoads:
			{(units loadOf: (self _module: 'a' fingerprint: 'a1') dependencies: #() references: #('b') artifact: nil).
			(units loadOf: (self _module: 'b' fingerprint: 'b1') dependencies: #() references: #('a') artifact: nil)}.

	self assert: ((registry referrersOf: 'a') collect: [ :loaded | loaded name ]) asArray equals: #('b').
	self assert: (registry isCurrent: 'a')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testRowanMakesSegmentsWithoutTextForLoadersThatCannotNameThem [
	| segment |
	segment := Rowan sourceUnits
		segmentKind: #'class'
		name: 'Policy'
		fingerprint: 'abc'
		children: {(Rowan sourceUnits segmentKind: #'method' name: 'renew' fingerprint: 'def' children: #())}.

	self deny: segment hasText.
	self assert: segment fingerprint equals: 'abc'.
	self assert: segment children first name equals: 'renew'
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
RwSourceRegistryTest >> testSiblingsOfOneNameAreKnownByTheirCountAmongThem [
	| module |
	module := self _doubled: 'RETRIES = 1' and: 'RETRIES = 2'.

	self assert: (module segmentNamed: 'RETRIES' ifAbsent: [ nil ]) fullText equals: 'RETRIES = 1'.
	self assert: (module segmentNamed: 'RETRIES#2' ifAbsent: [ nil ]) fullText equals: 'RETRIES = 2'.
	self assert: (module segmentNamed: 'RETRIES#3' ifAbsent: [ nil ]) isNil.
	self assert: (module segmentNamed: 'Box.size' ifAbsent: [ nil ]) fullText equals: '  get size'.
	self assert: (module segmentNamed: 'Box.size#2' ifAbsent: [ nil ]) fullText equals: '  set size'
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

{ #category : 'tests' }
RwSourceRegistryTest >> testTheArtifactOfAModuleThatIsNotLoadedIsRefused [
	self should: [ RwSourceRegistry new artifactOf: 'policies' ] raise: Error
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTheLockIsGivenUpWhenLoadingFails [
	| registry |
	registry := RwSourceRegistry new.

	self should: [ registry whileLoading: [ self error: 'the load failed' ] ] raise: Error.

	self assert: (System myLockKind: registry) equals: #'none'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTheModulesOfAFirstLoadAreRecordedInAnyOrderCyclesToo [
	| registry |
	registry := RwSourceRegistry new.

	registry recordLoad: (self _module: 'b' fingerprint: 'b1') dependencies: #('a').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b').

	self assert: (self _generationsIn: registry) equals: #('a 1' 'b 1').
	self assert: (registry isCurrent: 'a').
	self assert: (registry isCurrent: 'b')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTheModulesThatDependOnOneAreFound [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'c' fingerprint: 'c1').
	registry recordLoad: (self _module: 'b' fingerprint: 'b1') dependencies: #('c').
	registry recordLoad: (self _module: 'a' fingerprint: 'a1') dependencies: #('b' 'c').

	self assert: ((registry dependentsOf: 'c') collect: [ :loaded | loaded name ]) asArray equals: #('a' 'b').
	self assert: (registry dependentsOf: 'a') isEmpty.
	self assert: (registry loadedModuleNamed: 'a' ifAbsent: [ nil ]) dependencies equals: #('b' 'c')
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTheModulesThatReferToOneAreFoundApartFromThoseThatDependOnIt [
	| registry |
	registry := RwSourceRegistry new.
	registry recordLoad: (self _module: 'c' fingerprint: 'c1').
	registry recordLoad: (self _module: 'b' fingerprint: 'b1') references: #('c').
	registry
		recordLoad: (self _module: 'a' fingerprint: 'a1')
		dependencies: #('c')
		references: #('b')
		artifact: nil.

	self assert: ((registry referrersOf: 'c') collect: [ :loaded | loaded name ]) asArray equals: #('b').
	self assert: ((registry dependentsOf: 'c') collect: [ :loaded | loaded name ]) asArray equals: #('a').
	self assert: ((registry referrersOf: 'b') collect: [ :loaded | loaded name ]) asArray equals: #('a').
	self assert: (registry referrersOf: 'a') isEmpty
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTheRegistryIsLockedWhileLoadingAndNotAfter [
	| registry |
	registry := RwSourceRegistry new.

	self
		assert:
			(registry
				whileLoading: [
					registry whileLoading: [ self assert: (System myLockKind: registry) equals: #'write' ].
					self assert: (System myLockKind: registry) equals: #'write'.
					#'loaded' ])
		equals: #'loaded'.
	self assert: (System myLockKind: registry) equals: #'none'
]

{ #category : 'tests' }
RwSourceRegistryTest >> testTwoModulesKeptWithoutTextAreComparedByFingerprint [
	| edited changes |
	edited := self
		_replace: (self _lines: #('  def cancel' '    return None'))
		with: (self _lines: #('  def lapse' '    return None'))
		in: (self _replace: 'RATE = 3' with: 'RATE = 4' in: self _policies).

	changes := (self _moduleWithoutText: edited) changesFrom: (self _moduleWithoutText: self _policies).

	self assert: (self _qualifiedNamesOf: changes) equals: #('changed statement 2' 'added Policy.lapse' 'removed Policy.cancel').
	changes
		do: [ :change |
			self assert: change oldText isNil.
			self assert: change newText isNil ]
]

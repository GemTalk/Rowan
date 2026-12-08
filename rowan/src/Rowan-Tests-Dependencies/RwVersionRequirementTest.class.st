"
Tests for RwVersionRequirement: reading a dependency spec, allowing and intersecting versions, and parsing version tags.
"
Class {
	#name : 'RwVersionRequirementTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwVersionRequirementTest >> requirement: aKey is: aString [

	^ self requirementFrom: (Dictionary new at: aKey put: aString; yourself)

]

{ #category : 'private' }
RwVersionRequirementTest >> requirementFrom: aDictionary [

	^ RwVersionRequirement fromDependencySpec: aDictionary

]

{ #category : 'tests' }
RwVersionRequirementTest >> testExact [

	| requirement |
	requirement := self requirementFrom: (Dictionary new at: #exact put: '1.2.3'; yourself).
	self assert: (requirement allows: (self version: '1.2.3')).
	self deny: (requirement allows: (self version: '1.2.4')).
	self deny: (requirement allows: (self version: '1.2.2'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testFromAllowsUpToNextMajor [

	| requirement |
	requirement := self requirementFrom: (Dictionary new at: #from put: '2.1.0'; yourself).
	self assert: (requirement allows: (self version: '2.1.0')).
	self assert: (requirement allows: (self version: '2.9.9')).
	self assert: (requirement allows: (self version: '2.1.1')).
	self deny: (requirement allows: (self version: '2.0.9')).
	self deny: (requirement allows: (self version: '3.0.0')).
	self assert: requirement printString = '>= 2.1.0, < 3.0.0'

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersect [

	| from upToMinor both exact |
	from := self requirementFrom: (Dictionary new at: #from put: '2.1.0'; yourself).
	upToMinor := self requirementFrom: (Dictionary new at: #upToNextMinor put: '2.3.0'; yourself).
	both := from intersect: upToMinor.
	self assert: both printString = '>= 2.3.0, < 2.4.0'.
	self deny: both isEmpty.
	exact := self requirementFrom: (Dictionary new at: #exact put: '1.0.0'; yourself).
	self assert: (exact intersect: (self requirementFrom: (Dictionary new at: #from put: '2.0.0'; yourself))) isEmpty.
	self assert: ((self requirementFrom: (Dictionary new at: #from put: '2.0.0'; yourself)) intersect: exact) isEmpty

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectExactAndExact [

	| a |
	a := self requirement: #exact is: '1.0.0'.
	self assert: ((a intersect: (self requirement: #exact is: '1.0.0')) allows: (self version: '1.0.0')).
	self deny: (a intersect: (self requirement: #exact is: '1.0.0')) isEmpty.
	self assert: (a intersect: (self requirement: #exact is: '1.0.1')) isEmpty

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectExactOnBoundary [

	| both |
	both := (self requirement: #exact is: '2.0.0') intersect: (self requirement: #from is: '2.0.0').
	self deny: both isEmpty.
	self assert: (both allows: (self version: '2.0.0')).
	self deny: (both allows: (self version: '2.0.1'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectInvariant [

	| requirements versions |
	requirements := OrderedCollection new.
	requirements
		add: (self requirement: #exact is: '1.0.0');
		add: (self requirement: #exact is: '2.0.0');
		add: (self requirement: #exact is: '2.4.0-beta.1');
		add: (self requirement: #from is: '1.0.0');
		add: (self requirement: #from is: '2.1.0');
		add: (self requirement: #from is: '2.4.0-beta.1');
		add: (self requirement: #from is: '2.0.0');
		add: (self requirement: #upToNextMinor is: '2.3.0');
		add: (self requirement: #upToNextMinor is: '2.4.0-beta.1');
		add: (self requirementFrom: (Dictionary new at: #range put: #('1.0.0' '2.0.0'); yourself));
		add: (self requirementFrom: (Dictionary new at: #range put: #('1.5.0' '2.4.0'); yourself));
		add: (self requirementFrom: (Dictionary new at: #range put: #('2.4.0-beta.1' '3.0.0'); yourself)).
	versions := #('0.9.0' '1.0.0' '1.5.0' '1.9.9' '2.0.0' '2.1.0' '2.3.5' '2.4.0-beta.1' '2.4.0-beta.2' '2.4.0' '2.4.1-beta.1' '2.5.0' '3.0.0' '3.0.0-rc.1')
		collect: [ :each | self version: each ].
	requirements
		do: [ :a | 
			requirements
				do: [ :b | 
					| both |
					both := a intersect: b.
					versions
						do: [ :v | 
							self
								assert: (both allows: v) = ((a allows: v) and: [ b allows: v ])
								description: a printString , ' intersect ' , b printString , ' on ' , v printString ] ] ]

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectKeepsPreReleaseOptInOfBothSides [

	| both |
	both := (self requirement: #from is: '2.4.0-beta.1') intersect: (self requirement: #from is: '2.1.0').
	self deny: (both allows: (self version: '2.4.0-beta.2')).
	self assert: (both allows: (self version: '2.4.0')).
	both := (self requirement: #from is: '2.4.0-beta.1') intersect: (self requirement: #from is: '2.4.0-alpha.1').
	self assert: (both allows: (self version: '2.4.0-beta.2')).
	both := (self requirement: #from is: '2.4.0-beta.1') intersect: (self requirement: #from is: '2.4.0-beta.1').
	self assert: (both allows: (self version: '2.4.0-beta.2'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectRangesWithUpperTie [

	| both |
	both := (self requirementFrom: (Dictionary new at: #range put: #('1.0.0' '2.0.0'); yourself))
		intersect: (self requirementFrom: (Dictionary new at: #range put: #('1.5.0' '2.0.0'); yourself)).
	self assert: both printString = '>= 1.5.0, < 2.0.0'.
	self deny: (both allows: (self version: '2.0.0')).
	self assert: (both allows: (self version: '1.9.9'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIntersectTouchingExclusiveBoundIsEmpty [

	| a b |
	a := self requirementFrom: (Dictionary new at: #range put: #('1.0.0' '2.0.0'); yourself).
	b := self requirement: #from is: '2.0.0'.
	self assert: (a intersect: b) isEmpty.
	self assert: (b intersect: a) isEmpty

]

{ #category : 'tests' }
RwVersionRequirementTest >> testIsExact [

	| exact |
	exact := self requirement: #exact is: '1.2.3'.
	self assert: exact isExact.
	self assert: (exact intersect: (self requirement: #from is: '1.0.0')) isExact.
	self deny: (exact intersect: (self requirement: #exact is: '1.2.4')) isExact.
	self deny: (self requirement: #from is: '1.2.3') isExact.
	self deny: (self requirement: #upToNextMinor is: '1.2.3') isExact.
	self deny: (self requirementFrom: (Dictionary new at: #range put: #('1.2.3' '1.2.4'); yourself)) isExact

]

{ #category : 'tests' }
RwVersionRequirementTest >> testNoRequirementIsNil [

	self assert: (self requirementFrom: Dictionary new) isNil

]

{ #category : 'tests' }
RwVersionRequirementTest >> testPreReleaseOnlyWhenAsked [

	| requirement |
	requirement := self requirementFrom: (Dictionary new at: #from put: '2.1.0'; yourself).
	self deny: (requirement allows: (self version: '2.4.0-beta.1')).
	requirement := self requirementFrom: (Dictionary new at: #from put: '2.4.0-beta.1'; yourself).
	self assert: (requirement allows: (self version: '2.4.0-beta.2')).
	self assert: (requirement allows: (self version: '2.4.0')).
	self deny: (requirement allows: (self version: '2.5.0-beta.1'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testRange [

	| requirement |
	requirement := self requirementFrom: (Dictionary new at: #range put: #('1.0.0' '1.5.0'); yourself).
	self assert: (requirement allows: (self version: '1.4.9')).
	self assert: (requirement allows: (self version: '1.0.0')).
	self deny: (requirement allows: (self version: '1.5.0'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testTwoRequirementsIsAnError [

	self
		should: [ self requirementFrom: (Dictionary new at: #from put: '1.0.0'; at: #exact put: '1.0.0'; yourself) ]
		raise: Error

]

{ #category : 'tests' }
RwVersionRequirementTest >> testUpToNextMinor [

	| requirement |
	requirement := self requirementFrom: (Dictionary new at: #upToNextMinor put: '1.3.0'; yourself).
	self assert: (requirement allows: (self version: '1.3.5')).
	self deny: (requirement allows: (self version: '1.4.0'))

]

{ #category : 'tests' }
RwVersionRequirementTest >> testVersionFromTag [

	self assert: (RwVersionRequirement versionFromTag: '2.3.1') printString = '2.3.1'.
	self assert: (RwVersionRequirement versionFromTag: 'v2.3.1') printString = '2.3.1'.
	self assert: (RwVersionRequirement versionFromTag: 'v2.3.1-rc.1+b5') printString = '2.3.1-rc.1+b5'.
	self assert: (RwVersionRequirement versionFromTag: 'archive/main372') isNil.
	self assert: (RwVersionRequirement versionFromTag: 'v.1.1.0-candidate') isNil.
	self assert: (RwVersionRequirement versionFromTag: 'latest') isNil.
	self assert: (RwVersionRequirement versionFromTag: '2.3') isNil.
	self assert: (RwVersionRequirement versionFromTag: 'vv2.3.1') isNil.
	self assert: (RwVersionRequirement versionFromTag: '') isNil

]

{ #category : 'private' }
RwVersionRequirementTest >> version: aString [

	^ RwSemanticVersionNumber fromString: aString

]

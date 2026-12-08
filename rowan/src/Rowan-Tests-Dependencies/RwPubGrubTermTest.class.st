"
Tests for RwPubGrubTerm, the terms of the PubGrub solver: sets of a package's versions, positive or negative, with exact set operations.
"
Class {
	#name : 'RwPubGrubTermTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwPubGrubTermTest >> allowedIn: aTerm [

	^ (aTerm allowedVersions collect: [ :each | each printString ]) asArray

]

{ #category : 'private' }
RwPubGrubTermTest >> package [
	"foo, published at 1.0.0, 1.1.0-beta.1, 1.1.0 and 2.0.0"

	^ RwPubGrubPackage
		name: 'foo'
		versions:
			(#('1.0.0' '1.1.0-beta.1' '1.1.0' '2.0.0') collect: [ :each | { (RwSemanticVersionNumber fromString: each). 'c' , each } ])

]

{ #category : 'private' }
RwPubGrubTermTest >> term: aPackage key: aKey version: aString [

	^ RwPubGrubTerm
		package: aPackage
		requirement: (RwVersionRequirement fromDependencySpec: (Dictionary new at: aKey put: aString; yourself))

]

{ #category : 'tests' }
RwPubGrubTermTest >> testDescription [

	| package any |
	package := self package.
	self assert: (self term: package key: #from version: '1.0.0') printString equals: 'foo >= 1.0.0, < 2.0.0'.
	self assert: (self term: package key: #from version: '1.0.0') negate printString equals: 'not foo >= 1.0.0, < 2.0.0'.
	any := RwPubGrubTerm package: package bits: package anyBits label: nil.
	self assert: any printString equals: 'every version of foo'.
	self assert: (any difference: (self term: package key: #exact version: '2.0.0')) printString equals: 'foo <= 1.1.0'.
	self assert: (any intersect: (self term: package key: #exact version: '1.1.0')) printString equals: 'foo = 1.1.0'.
	self assert: (RwPubGrubTerm package: package bits: (package bitForVersionAt: 3) label: nil) printString equals: 'foo 1.1.0'.
	self
		assert: (RwPubGrubTerm package: package bits: ((package bitForVersionAt: 1) bitOr: (package bitForVersionAt: 4)) label: nil) printString
		equals: 'foo 1.0.0 or 2.0.0'.
	self assert: RwPubGrubPackage root printString equals: 'the top-level project'

]

{ #category : 'tests' }
RwPubGrubTermTest >> testNegationAndSetOperations [

	| package from exact |
	package := self package.
	from := self term: package key: #from version: '1.0.0'.
	exact := self term: package key: #exact version: '1.1.0'.
	self assert: from isPositive.
	self deny: from negate isPositive.
	self assert: from negate negate bits equals: from bits.
	self assert: (self allowedIn: (from intersect: exact)) equals: #('1.1.0').
	self assert: (self allowedIn: (from intersect: exact negate)) equals: #('1.0.0').
	self assert: (from intersect: exact negate) isPositive.
	self assert: (self allowedIn: (exact negate intersect: from)) equals: #('1.0.0').
	self deny: (from negate intersect: exact negate) isPositive.
	self assert: (self allowedIn: (from difference: exact)) equals: #('1.0.0').
	self assert: (self allowedIn: ((self term: package key: #exact version: '2.0.0') union: exact)) equals: #('1.1.0' '2.0.0').
	self assert: ((from intersect: exact negate) intersect: exact) isEmpty.
	self deny: (from intersect: exact) isEmpty

]

{ #category : 'tests' }
RwPubGrubTermTest >> testRequirementTerms [
	"A term allows the published versions its requirement allows, plus the unpublished ones between them when the requirement allows any: those can never be chosen, but they keep a requirement that no published version meets from being empty, and requirements that share no version from overlapping"

	| package missing |
	package := self package.
	self assert: (self allowedIn: (self term: package key: #from version: '1.0.0')) equals: #('1.0.0' '1.1.0').
	self assert: (self allowedIn: (self term: package key: #from version: '1.1.0-beta.1')) equals: #('1.1.0-beta.1' '1.1.0').
	missing := self term: package key: #exact version: '9.9.9'.
	self assert: (self allowedIn: missing) equals: #().
	self deny: missing isEmpty.
	self assert: (missing intersect: (self term: package key: #exact version: '1.1.0')) isEmpty.
	self deny: (missing intersect: (self term: package key: #from version: '9.0.0')) isEmpty.
	self assert: ((self term: package key: #from version: '1.0.0') intersect: (self term: package key: #from version: '2.0.0')) isEmpty.
	self assert: ((self term: package key: #upToNextMinor version: '1.0.0') intersect: (self term: package key: #exact version: '1.1.5')) isEmpty.
	self deny: ((self term: package key: #from version: '1.0.0') intersect: (self term: package key: #exact version: '1.5.0')) isEmpty

]

{ #category : 'tests' }
RwPubGrubTermTest >> testSatisfactionAndDisjointness [

	| package from exact |
	package := self package.
	from := self term: package key: #from version: '1.0.0'.
	exact := self term: package key: #exact version: '1.1.0'.
	self assert: (exact satisfies: from).
	self deny: (from satisfies: exact).
	self assert: (exact satisfies: (self term: package key: #exact version: '2.0.0') negate).
	self assert: (from negate isDisjointFrom: exact).
	self deny: (from isDisjointFrom: exact).
	self assert: ((RwPubGrubTerm package: package bits: package allBits label: nil) satisfies: from negate) not

]

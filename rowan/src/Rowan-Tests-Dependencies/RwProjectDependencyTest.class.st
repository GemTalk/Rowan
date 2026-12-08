"
Tests for RwProjectDependency and for the #dependencies of a project specification: identity, the rule that exactly one way of choosing a version is given, and reading and writing project.ston.
"
Class {
	#name : 'RwProjectDependencyTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwProjectDependencyTest >> dependencyFrom: pairs [
	"pairs is an Array of key, value, key, value ..."

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwProjectDependencyTest >> specWithTwoDependencies [

	^ RwProjectSpecificationV3 new
		projectName: 'Example';
		dependencies:
				{(self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '1.2.0')).
				(self dependencyFrom: #(#localPath '../HttpClient' #loadSpec 'Standalone'))};
		yourself

]

{ #category : 'tests' }
RwProjectDependencyTest >> testAccessors [

	| dependency |
	dependency := self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '1.2.0' #loadSpec 'Standalone').
	self assert: dependency url equals: 'https://github.com/acme/Money.git'.
	self assert: dependency localPath isNil.
	self assert: dependency branch isNil.
	self assert: dependency commit isNil.
	self assert: dependency loadSpecName equals: 'Standalone'.
	self assert: (dependency requirement allows: '1.5.0' asRwSemanticVersionNumber).
	self deny: (dependency requirement allows: '2.0.0' asRwSemanticVersionNumber).
	self assert: (self dependencyFrom: #(#url 'u/Money.git' #branch 'main')) branch equals: 'main'.
	self assert: (self dependencyFrom: #(#url 'u/Money.git' #commit 'abc123')) commit equals: 'abc123'.
	self assert: (self dependencyFrom: #(#localPath '../Money')) requirement isNil

]

{ #category : 'tests' }
RwProjectDependencyTest >> testDuplicateIdentityIsAnError [

	| first second |
	first := self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '1.0.0').
	second := self dependencyFrom: #(#url 'https://github.com/other/money.git' #branch 'main').
	self should: [ RwProjectSpecificationV3 new dependencies: {first. second} ] raise: Error

]

{ #category : 'tests' }
RwProjectDependencyTest >> testExactlyOneKind [

	self should: [ self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0' #branch 'main') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #commit 'abc' #branch 'main') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git') ] raise: Error.
	self should: [ self dependencyFrom: #(#localPath '../Money' #branch 'main') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0' #exact '1.0.0') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #range #('1.0.0' '2.0.0') #branch 'main') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #commit 'abc' #from '1.0.0') ] raise: Error

]

{ #category : 'tests' }
RwProjectDependencyTest >> testIdentityFromLocalPath [

	self assert: (self dependencyFrom: #(#localPath '../HttpClient')) identity equals: 'HttpClient'.
	self assert: (self dependencyFrom: #(#localPath '../HttpClient/')) identity equals: 'HttpClient'

]

{ #category : 'tests' }
RwProjectDependencyTest >> testIdentityFromUrl [

	self
		assert: (self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '1.0.0')) identity
		equals: 'Money'.
	self
		assert: (self dependencyFrom: #(#url 'git@github.com:GemTalk/mcp_server.git' #from '1.0.0')) identity
		equals: 'mcp_server'.
	self
		assert: (self dependencyFrom: #(#url 'https://github.com/acme/Money' #from '1.0.0')) identity
		equals: 'Money'

]

{ #category : 'tests' }
RwProjectDependencyTest >> testNeedsUrlOrLocalPathButNotBoth [

	self should: [ self dependencyFrom: #(#from '1.0.0') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #localPath '../Money') ] raise: Error

]

{ #category : 'tests' }
RwProjectDependencyTest >> testOptionLikeValuesAreRefused [
	"A url, local path, branch or commit starting with $- could be read by git as an option"

	self should: [ self dependencyFrom: #(#url '--upload-pack=touch /tmp/x' #from '1.0.0') ] raise: Error.
	self should: [ self dependencyFrom: #(#localPath '-x') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #branch '--orphan') ] raise: Error.
	self should: [ self dependencyFrom: #(#url 'u/Money.git' #commit '-abc') ] raise: Error.
	self assert: (self dependencyFrom: #(#url 'u/Money-x.git' #branch 'feature-x')) branch equals: 'feature-x'

]

{ #category : 'tests' }
RwProjectDependencyTest >> testProjectSpecRoundTrip [

	| spec directory file contents copy |
	spec := self specWithTwoDependencies.
	directory := RwAbstractV2Test _testRowanProjectsSandbox / 'RwProjectDependencyTestSpec'.
	directory ensureDeleteAll.
	[ 
	(directory / spec projectSpecPath) ensureCreateDirectory.
	spec exportTo: directory.
	file := directory / spec projectSpecPath / spec specName , 'ston'.
	contents := file readStreamDo: [ :stream | stream contents ].
	self assert: (contents indexOfSubCollection: 'dependencies') > 0.
	copy := RwSpecification fromFile: file pathString ]
		ensure: [ directory ensureDeleteAll ].
	self assert: copy dependencies size equals: 2.
	self assert: (copy dependencies collect: [ :each | each identity ]) asArray equals: #('Money' 'HttpClient').
	self assert: copy dependencies asArray equals: spec dependencies asArray.
	self assert: (copy dependencies collect: [ :each | each asSpec ]) asArray equals: (spec dependencies collect: [ :each | each asSpec ]) asArray.
	self assert: copy _dependencies equals: spec _dependencies

]

{ #category : 'tests' }
RwProjectDependencyTest >> testProjectSpecWithoutDependenciesUnchanged [

	| spec |
	spec := RwProjectSpecificationV3 new projectName: 'Example'; yourself.
	self assert: spec dependencies equals: #().
	self assert: ((STON toString: spec) indexOfSubCollection: 'dependencies') equals: 0.
	spec dependencies: #().
	self assert: ((STON toString: spec) indexOfSubCollection: 'dependencies') equals: 0.
	self assert: spec equals: (STON fromString: (STON toString: spec))

]

{ #category : 'tests' }
RwProjectDependencyTest >> testReadDuplicateIdentityRaisesFromDependencies [
	"STON sets the instance variable directly, so the check must also happen when reading"

	| spec |
	spec := STON
		fromString:
			'RwProjectSpecificationV3 { #projectName : ''Example'', #dependencies : [ { #url : ''u/Money.git'', #from : ''1.0.0'' }, { #url : ''v/money.git'', #branch : ''main'' } ] }'.
	self should: [ spec dependencies ] raise: Error

]

{ #category : 'tests' }
RwProjectDependencyTest >> testReadInvalidEntryRaisesFromDependencies [

	| spec |
	spec := STON
		fromString:
			'RwProjectSpecificationV3 { #projectName : ''Example'', #dependencies : [ { #url : ''u/Money.git'', #from : ''1.0.0'', #branch : ''main'' } ] }'.
	self should: [ spec dependencies ] raise: Error

]

{ #category : 'tests' }
RwProjectDependencyTest >> testResolvedProjectDependencies [

	| resolvedProject |
	resolvedProject := RwResolvedProjectV2 new
		_projectSpecification: self specWithTwoDependencies;
		yourself.
	self assert: (resolvedProject dependencies collect: [ :each | each identity ]) asArray equals: #('Money' 'HttpClient')

]

{ #category : 'tests' }
RwProjectDependencyTest >> testSpecEqualityAndCopyIncludeDependencies [

	| spec other |
	spec := self specWithTwoDependencies.
	other := self specWithTwoDependencies.
	self assert: spec equals: other.
	self assert: spec hash equals: other hash.
	other dependencies: {(self dependencyFrom: #(#url 'u/Money.git' #branch 'main'))}.
	self deny: spec = other.
	self assert: spec copyAsV4 dependencies asArray equals: spec dependencies asArray

]

{ #category : 'tests' }
RwProjectDependencyTest >> testSpecificationFromBeforeDependenciesHasNone [
	"In an image upgraded in place, the specifications of projects loaded before the upgrade are instances of an earlier version of their class, which has no #dependencies. Such a project has no dependencies: asking must not fail, or every load and class compile in it fails. RwSpecification stands in for that earlier version here."

	| project |
	self deny: (RwSpecification new respondsTo: #dependencies).
	project := RwResolvedProjectV2 new
		_projectSpecification: RwSpecification new;
		yourself.
	self assert: project dependencies equals: #()

]

{ #category : 'tests' }
RwProjectDependencyTest >> testStringKeysAreAccepted [

	| dependency |
	dependency := RwProjectDependency
		fromSpec: (Dictionary new at: 'url' put: 'u/Money.git'; at: 'from' put: '1.0.0'; yourself).
	self assert: dependency identity equals: 'Money'.
	self assert: dependency url equals: 'u/Money.git'

]

"
Tests for resolving version ranges with PubGrub (RwPubGrubSolver, through RwDependencyResolver) against an RwFakeDependencySource. The first six are the examples of Natalie Weizenbaum's description of the algorithm (dart-lang/pub doc/solver.md), with ^1.0.0 written as #from '1.0.0'.
"
Class {
	#name : 'RwPubGrubSolverTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwPubGrubSolverTest >> dependencyOn: identity key: aKey version: aVersionOrArray [

	^ RwProjectDependency
		fromSpec:
			(Dictionary new
				at: #url put: 'https://example.com/' , identity , '.git';
				at: aKey put: aVersionOrArray;
				yourself)

]

{ #category : 'private' }
RwPubGrubSolverTest >> explanationOfConflictIn: aBlock [
	"Answer the explanation of the RwDependencyConflict aBlock signals, failing the test if it signals none or another Error"

	[ 
	aBlock
		on: RwDependencyConflict
		do: [ :ex | ^ ex explanation ] ]
		on: Error
		do: [ :ex | self assert: false description: 'Expected a conflict, not: ' , ex description ].
	self assert: false description: 'Expected a conflict'

]

{ #category : 'private' }
RwPubGrubSolverTest >> from: identity [

	^ self dependencyOn: identity key: #from version: '1.0.0'

]

{ #category : 'private' }
RwPubGrubSolverTest >> resolve: dependencies in: source [

	^ self resolve: dependencies in: source previous: nil update: #()

]

{ #category : 'private' }
RwPubGrubSolverTest >> resolve: dependencies in: source previous: previous update: identitiesOrNil [
	"Answer the resolved dependencies, failing the test if resolving signals an Error"

	^ [
	(self resolverOn: source)
		update: identitiesOrNil;
		resolve: dependencies previous: previous ]
		on: Error
		do: [ :ex | self assert: false description: 'Resolving signalled: ' , ex description ]

]

{ #category : 'private' }
RwPubGrubSolverTest >> resolverOn: aSource [
	"A resolver for the top-level project named App"

	^ (RwDependencyResolver source: aSource)
		projectName: 'App';
		yourself

]

{ #category : 'private' }
RwPubGrubSolverTest >> sourceWith: anArray [
	"anArray holds, for each version, the identity, the version and the dependencies at it. The commit is identity-version."

	| source |
	source := RwFakeDependencySource new.
	anArray
		do: [ :each | source addIdentity: (each at: 1) version: (each at: 2) commit: (each at: 1) , '-' , (each at: 2) dependencies: (each at: 3) ].
	^ source

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testAvoidingConflictDuringDecisionMaking [
	"Choosing foo 1.1.0 would conflict with bar ^1.0.0, so foo 1.0.0 is chosen"

	| source |
	source := self
		sourceWith:
			{ { 'foo'. '1.0.0'. #() }. { 'foo'. '1.1.0'. { (self dependencyOn: 'bar' key: #from version: '2.0.0') } }. { 'bar'. '1.0.0'. #() }.
			{ 'bar'. '1.1.0'. #() }. { 'bar'. '2.0.0'. #() } }.
	self
		assert: (self versionsIn: (self resolve: { (self from: 'foo'). (self from: 'bar') } in: source))
		equals: #('bar' '1.1.0' 'foo' '1.0.0')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testBranchingErrorReporting [
	"No version of foo works, for two different reasons; the explanation numbers the line it refers back to"

	| source explanation |
	source := self
		sourceWith:
			{ { 'foo'. '1.0.0'. { (self from: 'a'). (self from: 'b') } }. { 'foo'. '1.1.0'. { (self from: 'x'). (self from: 'y') } }.
			{ 'a'. '1.0.0'. { (self dependencyOn: 'b' key: #from version: '2.0.0') } }. { 'b'. '1.0.0'. #() }. { 'b'. '2.0.0'. #() }.
			{ 'x'. '1.0.0'. { (self dependencyOn: 'y' key: #from version: '2.0.0') } }. { 'y'. '1.0.0'. #() }. { 'y'. '2.0.0'. #() } }.
	explanation := self explanationOfConflictIn: [ (self resolverOn: source) resolve: { (self from: 'foo') } previous: nil ].
	#('foo >= 1.0.0, < 2.0.0' 'a >= 1.0.0, < 2.0.0' 'b >= 1.0.0, < 2.0.0' 'b >= 2.0.0, < 3.0.0' 'x >= 1.0.0, < 2.0.0' 'y >= 1.0.0, < 2.0.0' 'y >= 2.0.0, < 3.0.0' '(1)')
		do: [ :each | self assert: (explanation includesString: each) description: 'Expected ' , each printString , ' in ' , explanation ]

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testConflictResolutionWithPartialSatisfier [
	"foo 1.1.0 needs target ^1.0.0 through left, right and shared together; the top-level project needs target ^2.0.0"

	| source |
	source := self
		sourceWith:
			{ { 'foo'. '1.0.0'. #() }. { 'foo'. '1.1.0'. { (self from: 'left'). (self from: 'right') } }.
			{ 'left'. '1.0.0'. { (self dependencyOn: 'shared' key: #range version: #('1.0.0' '9.0.0')) } }.
			{ 'right'. '1.0.0'. { (self dependencyOn: 'shared' key: #range version: #('0.0.0' '2.0.0')) } }.
			{ 'shared'. '1.0.0'. { (self from: 'target') } }. { 'shared'. '2.0.0'. #() }. { 'target'. '1.0.0'. #() }.
			{ 'target'. '2.0.0'. #() } }.
	self
		assert: (self versionsIn: (self resolve: { (self from: 'foo'). (self dependencyOn: 'target' key: #from version: '2.0.0') } in: source))
		equals: #('foo' '1.0.0' 'target' '2.0.0')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testLinearErrorReporting [
	"The top-level project needs baz ^1.0.0, and through foo and bar baz ^3.0.0; the explanation is one chain, naming each requirement"

	| source explanation |
	source := self
		sourceWith:
			{ { 'foo'. '1.0.0'. { (self dependencyOn: 'bar' key: #from version: '2.0.0') } }.
			{ 'bar'. '2.0.0'. { (self dependencyOn: 'baz' key: #from version: '3.0.0') } }. { 'baz'. '1.0.0'. #() }. { 'baz'. '3.0.0'. #() } }.
	explanation := self
		explanationOfConflictIn: [ (self resolverOn: source) resolve: { (self from: 'foo'). (self from: 'baz') } previous: nil ].
	#('foo >= 1.0.0, < 2.0.0' 'bar >= 2.0.0, < 3.0.0' 'baz >= 3.0.0, < 4.0.0' 'baz >= 1.0.0, < 2.0.0' 'the top-level project')
		do: [ :each | self assert: (explanation includesString: each) description: 'Expected ' , each printString , ' in ' , explanation ].
	self deny: (explanation includesString: '(1)')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testNewestPreferred [

	| source resolved |
	source := self
		sourceWith: { { 'Money'. '1.0.0'. #() }. { 'Money'. '1.2.0'. #() }. { 'Money'. '1.1.0'. #() }. { 'Money'. '2.0.0'. #() } }.
	resolved := self resolve: { (self from: 'Money') } in: source.
	self assert: (self versionsIn: resolved) equals: #('Money' '1.2.0').
	self assert: (resolved pinFor: 'Money') commit equals: 'Money-1.2.0'.
	self assert: (resolved pinFor: 'Money') url equals: 'https://example.com/Money.git'.
	self assert: (resolved pinFor: 'Money') requiredBy equals: #('App').
	self
		assert: (self versionsIn: (self resolve: { (self dependencyOn: 'Money' key: #upToNextMinor version: '1.0.0') } in: source))
		equals: #('Money' '1.0.0')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testNoConflicts [

	| source resolved |
	source := self
		sourceWith: { { 'foo'. '1.0.0'. { (self from: 'bar') } }. { 'bar'. '1.0.0'. #() }. { 'bar'. '2.0.0'. #() } }.
	resolved := self resolve: { (self from: 'foo') } in: source.
	self assert: (self versionsIn: resolved) equals: #('bar' '1.0.0' 'foo' '1.0.0').
	self assert: (resolved pinFor: 'bar') commit equals: 'bar-1.0.0'.
	self assert: (resolved pinFor: 'bar') requiredBy equals: #('foo').
	self assert: (resolved pinFor: 'foo') requiredBy equals: #('App')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testPerformingConflictResolution [
	"foo 2.0.0 needs bar, which needs foo ^1.0.0, so foo 2.0.0 can never be chosen"

	| source |
	source := self
		sourceWith:
			{ { 'foo'. '1.0.0'. #() }. { 'foo'. '2.0.0'. { (self from: 'bar') } }. { 'bar'. '1.0.0'. { (self from: 'foo') } } }.
	self
		assert: (self versionsIn: (self resolve: { (self dependencyOn: 'foo' key: #range version: #('1.0.0' '3.0.0')) } in: source))
		equals: #('foo' '1.0.0')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testPreReleaseNotChosenUnlessAsked [

	| source |
	source := self sourceWith: { { 'Money'. '1.0.0'. #() }. { 'Money'. '1.1.0-beta.1'. #() } }.
	self assert: (self versionsIn: (self resolve: { (self from: 'Money') } in: source)) equals: #('Money' '1.0.0').
	self
		assert: (self versionsIn: (self resolve: { (self dependencyOn: 'Money' key: #from version: '1.1.0-beta.1') } in: source))
		equals: #('Money' '1.1.0-beta.1')

]

{ #category : 'tests' }
RwPubGrubSolverTest >> testPreviousPinKeptWhenStillAllowed [

	| source previous |
	source := self
		sourceWith:
			{ { 'Invoices'. '1.0.0'. { (self from: 'Money') } }. { 'Money'. '1.0.0'. #() }. { 'Money'. '1.1.0'. #() }.
			{ 'Money'. '1.2.0'. #() } }.
	previous := RwResolvedDependencies new
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'Money';
								at: #url put: 'https://example.com/Money.git';
								at: #version put: '1.1.0';
								at: #commit put: 'Money-1.1.0';
								at: #requiredBy put: #('Invoices');
								yourself));
		yourself.
	self
		assert: (self versionsIn: (self resolve: { (self from: 'Invoices') } in: source previous: previous update: #()))
		equals: #('Invoices' '1.0.0' 'Money' '1.1.0').
	self
		assert: (self versionsIn: (self resolve: { (self from: 'Invoices') } in: source previous: previous update: #('Money')))
		equals: #('Invoices' '1.0.0' 'Money' '1.2.0').
	self
		assert:
			(self
				versionsIn:
					(self
						resolve: { (self from: 'Invoices'). (self dependencyOn: 'Money' key: #range version: #('1.2.0' '2.0.0')) }
						in: source
						previous: previous
						update: #()))
		equals: #('Invoices' '1.0.0' 'Money' '1.2.0')

]

{ #category : 'private' }
RwPubGrubSolverTest >> versionsIn: anRwResolvedDependencies [
	"identity, version, identity, version ..."

	| result |
	result := OrderedCollection new.
	anRwResolvedDependencies pins
		do: [ :each |
			result
				add: each identity;
				add: each version ].
	^ result asArray

]

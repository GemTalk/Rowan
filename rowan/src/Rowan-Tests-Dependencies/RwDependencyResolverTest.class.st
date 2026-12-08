"
Tests for RwDependencyResolver (exact versions, branches, commits and local paths, and the rules around them) against an RwFakeDependencySource. Ranges are tested in RwPubGrubSolverTest.
"
Class {
	#name : 'RwDependencyResolverTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwDependencyResolverTest >> dependencyFrom: pairs [
	"pairs is an Array of key, value, key, value ..."

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwDependencyResolverTest >> descriptionOfErrorIn: aBlock [
	"Answer the description of the Error aBlock signals, or nil if it signals none"

	aBlock
		on: Error
		do: [ :ex | ^ ex description ].
	^ nil

]

{ #category : 'private' }
RwDependencyResolverTest >> explanationOfConflictIn: aBlock [
	"Answer the explanation of the RwDependencyConflict aBlock signals, or nil if it signals none"

	aBlock
		on: RwDependencyConflict
		do: [ :ex | ^ ex explanation ].
	^ nil

]

{ #category : 'private' }
RwDependencyResolverTest >> pinFrom: pairs [

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwDependencyPin fromSpec: spec

]

{ #category : 'private' }
RwDependencyResolverTest >> pinIn: anRwResolvedDependencies for: identity [
	"Answer the pin for identity, failing the test if there is none"

	| pin |
	pin := anRwResolvedDependencies pinFor: identity.
	self assert: pin notNil description: 'No pin for ' , identity.
	^ pin

]

{ #category : 'private' }
RwDependencyResolverTest >> resolverOn: aSource [
	"A resolver for the top-level project named App"

	^ (RwDependencyResolver source: aSource)
		projectName: 'App';
		yourself

]

{ #category : 'private' }
RwDependencyResolverTest >> sourceWhereInvoicesNeedsMoney [
	"Invoices 1.0.0 needs Money exactly 1.5.0; Money also has 2.5.0 and a main branch"

	^ RwFakeDependencySource new
		addIdentity: 'Money' ref: 'main' commit: 'mon2' dependencies: #();
		addIdentity: 'Money' version: '1.5.0' commit: 'mon150' dependencies: #();
		addIdentity: 'Money' version: '2.5.0' commit: 'mon250' dependencies: #();
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.5.0')) };
		yourself

]

{ #category : 'private' }
RwDependencyResolverTest >> sourceWithBranches [
	"Money and Decimal each have a main branch that has moved on from an older commit"

	^ RwFakeDependencySource new
		addIdentity: 'Money' ref: 'main' commit: 'mon2' dependencies: #();
		addIdentity: 'Money' ref: 'mon1' commit: 'mon1' dependencies: #();
		addIdentity: 'Decimal' ref: 'main' commit: 'dec2' dependencies: #();
		addIdentity: 'Decimal' ref: 'dec1' commit: 'dec1' dependencies: #();
		yourself

]

{ #category : 'tests' }
RwDependencyResolverTest >> testBranchOnlyAtTopLevel [

	| source resolved money decimal |
	source := RwFakeDependencySource new
		addIdentity: 'Money' ref: 'main' commit: 'mon1' dependencies: #();
		addIdentity: 'Decimal' ref: 'dec1' commit: 'dec1' dependencies: #();
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv1' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')) };
		addIdentity: 'Reports' version: '1.0.0' commit: 'rep1' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #commit 'mon1')) };
		addIdentity: 'Ledger' version: '1.0.0' commit: 'led1' dependencies: { (self dependencyFrom: #(#localPath '../Money')) };
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #commit 'dec1')) }
		previous: nil.
	money := self pinIn: resolved for: 'Money'.
	self assert: money branch equals: 'main'.
	self assert: money commit equals: 'mon1'.
	self assert: money version isNil.
	self assert: money requiredBy equals: #('App').
	decimal := self pinIn: resolved for: 'Decimal'.
	self assert: decimal branch isNil.
	self assert: decimal commit equals: 'dec1'.
	self assert: decimal version isNil.
	#('Invoices' 'Reports' 'Ledger')
		do: [ :declarer | 
			| description |
			description := self
				descriptionOfErrorIn: [ 
					(self resolverOn: source)
						resolve: { (self dependencyFrom: { #url. 'https://example.com/' , declarer , '.git'. #exact. '1.0.0' }) }
						previous: nil ].
			self assert: description notNil.
			self assert: (description includesString: declarer).
			self assert: (description includesString: 'top-level') ]

]

{ #category : 'tests' }
RwDependencyResolverTest >> testCyclicDependenciesTerminate [

	| source resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '1.0.0')) };
		addIdentity: 'Decimal' version: '1.0.0' commit: 'dec100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) };
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Decimal' 'Money').
	self assert: (self pinIn: resolved for: 'Money') requiredBy equals: #('App' 'Decimal').
	self assert: (self pinIn: resolved for: 'Decimal') requiredBy equals: #('Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testExactConflictExplains [

	| source explanation |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.5.0')) };
		addIdentity: 'Reports' version: '1.0.0' commit: 'rep100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '2.5.0')) };
		addIdentity: 'Money' version: '1.5.0' commit: 'mon150' dependencies: #();
		addIdentity: 'Money' version: '2.5.0' commit: 'mon250' dependencies: #();
		yourself.
	explanation := self
		explanationOfConflictIn: [ 
			(self resolverOn: source)
				resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Reports.git' #exact '1.0.0')) }
				previous: nil ].
	self assert: explanation notNil.
	#('Money' 'Invoices' 'Reports' '1.5.0' '2.5.0') do: [ :each | self assert: (explanation includesString: each) ]

]

{ #category : 'tests' }
RwDependencyResolverTest >> testExactTransitive [

	| source resolved pins |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) };
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '2.0.0')) };
		addIdentity: 'Money' version: '1.1.0' commit: 'mon110' dependencies: #();
		addIdentity: 'Decimal' version: '2.0.0' commit: 'dec200' dependencies: #();
		addIdentity: 'Decimal' version: '2.1.0' commit: 'dec210' dependencies: #();
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	pins := resolved pins asArray.
	self assert: (pins collect: [ :each | each identity ]) equals: #('Decimal' 'Invoices' 'Money').
	self assert: (pins collect: [ :each | each version ]) equals: #('2.0.0' '1.0.0' '1.0.0').
	self assert: (pins collect: [ :each | each commit ]) equals: #('dec200' 'inv100' 'mon100').
	self
		assert: (pins collect: [ :each | each url ])
		equals: #('https://example.com/Decimal.git' 'https://example.com/Invoices.git' 'https://example.com/Money.git').
	self assert: (pins collect: [ :each | each requiredBy ]) equals: #(#('Money') #('App') #('Invoices')).
	self assert: (pins collect: [ :each | each branch ]) equals: #(nil nil nil)

]

{ #category : 'tests' }
RwDependencyResolverTest >> testExactVersionMissingConflicts [

	| source explanation |
	source := RwFakeDependencySource new
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: #();
		yourself.
	explanation := self
		explanationOfConflictIn: [ 
			(self resolverOn: source)
				resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '9.9.9')) }
				previous: nil ].
	self assert: explanation notNil.
	#('Money' '9.9.9') do: [ :each | self assert: (explanation includesString: each) ]

]

{ #category : 'tests' }
RwDependencyResolverTest >> testFixedDependencyIsNeitherPinnedNorFollowed [
	"A dependency the fixed: block claims (on a project the GemStone product ships) is left to the block, with who declared it: it is not pinned, and the source is not asked about it"

	| source claimed resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Rowan.git' #from '9.0.0')) };
		yourself.
	claimed := OrderedCollection new.
	self
		assert:
			(self
				descriptionOfErrorIn: [ 
					resolved := (self resolverOn: source)
						fixed: [ :dependency :declarer | 
							dependency identity = 'Rowan'
								and: [ 
									claimed add: declarer.
									true ] ];
						resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) } previous: nil ])
		equals: nil.
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Invoices').
	self assert: claimed asArray equals: #('Invoices')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testLocalPinHasNoVersion [

	| source resolved pin |
	source := RwFakeDependencySource new
		addIdentity: 'Money' localDependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '2.0.0')) };
		addIdentity: 'Decimal' version: '2.0.0' commit: 'dec200' dependencies: #();
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#localPath '../Money')) }
		previous: nil.
	pin := self pinIn: resolved for: 'Money'.
	self assert: pin isLocal.
	self assert: pin localPath equals: '../Money'.
	self assert: pin version isNil.
	self assert: pin commit isNil.
	self assert: pin url isNil.
	self assert: pin requiredBy equals: #('App').
	self assert: (self pinIn: resolved for: 'Decimal') commit equals: 'dec200'.
	self assert: (self pinIn: resolved for: 'Decimal') requiredBy equals: #('Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testPreviousPinKept [

	| source previous resolved ledger |
	source := self sourceWithBranches.
	source
		addIdentity: 'Ledger' version: '2.0.0' commit: 'led200b' dependencies: #();
		addIdentity: 'Ledger' ref: 'led200' commit: 'led200' dependencies: #().
	previous := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'https://example.com/Money.git' #branch 'main' #commit 'mon1'));
		addPin: (self pinFrom: #(#identity 'Ledger' #url 'https://example.com/Ledger.git' #version '2.0.0' #commit 'led200' #requiredBy #('Money')));
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Ledger.git' #exact '2.0.0')) }
		previous: previous.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon1'.
	self assert: (self pinIn: resolved for: 'Money') branch equals: 'main'.
	ledger := self pinIn: resolved for: 'Ledger'.
	self assert: ledger commit equals: 'led200'.
	self assert: ledger version equals: '2.0.0'.
	self assert: ledger requiredBy equals: #('App')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testPreviousPinNotSatisfyingIsReplaced [

	| source previous resolved |
	source := self sourceWithBranches.
	previous := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'https://example.com/Money.git' #branch 'develop' #commit 'mon1'));
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')) }
		previous: previous.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon2'.
	self assert: (self pinIn: resolved for: 'Money') branch equals: 'main'

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRangeResolved [
	"Ranges are resolved by PubGrub (see RwPubGrubSolverTest)"

	| source resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: #();
		yourself.
	self
		assert:
			(self
				descriptionOfErrorIn: [ 
					resolved := (self resolverOn: source)
						resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #from '1.0.0')) }
						previous: nil ])
		equals: nil.
	self assert: (self pinIn: resolved for: 'Money') version equals: '1.0.0'.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon100'

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRequiredByDiamondIsSortedIgnoringCase [
	"Money is required by the top-level project and by two of its dependencies: the pin lists all three, sorted without regard to case"

	| source resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) };
		addIdentity: 'Reports' version: '1.0.0' commit: 'rep100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #from '1.0.0')) };
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: #();
		yourself.
	resolved := (self resolverOn: source)
		projectName: 'billing';
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Reports.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (self pinIn: resolved for: 'Money') requiredBy equals: #('billing' 'Invoices' 'Reports').
	self assert: (self pinIn: resolved for: 'Invoices') requiredBy equals: #('billing').
	self assert: (self pinIn: resolved for: 'Reports') requiredBy equals: #('billing')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRequiredByDirectAndTransitive [
	"A pin of a top-level dependency lists the top-level project; a pin of a dependency only another dependency needs lists that dependency's identity"

	| source resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) };
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #from '2.0.0')) };
		addIdentity: 'Decimal' version: '2.0.0' commit: 'dec200' dependencies: #();
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (self pinIn: resolved for: 'Invoices') requiredBy equals: #('App').
	self assert: (self pinIn: resolved for: 'Money') requiredBy equals: #('Invoices').
	self assert: (self pinIn: resolved for: 'Decimal') requiredBy equals: #('Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRequiredByDropsRemovedTopLevelDependency [
	"Once Reports is no longer a top-level dependency, the pins only it required go, and a pin another dependency still requires stays, no longer listing Reports"

	| source previous resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '1.0.0')) };
		addIdentity: 'Reports' version: '1.0.0' commit: 'rep100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Ledger.git' #exact '1.0.0')) };
		addIdentity: 'Decimal' version: '1.0.0' commit: 'dec100' dependencies: #();
		addIdentity: 'Ledger' version: '1.0.0' commit: 'led100' dependencies: #();
		yourself.
	previous := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Reports.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (self pinIn: previous for: 'Decimal') requiredBy equals: #('Invoices' 'Reports').
	self assert: (self pinIn: previous for: 'Ledger') requiredBy equals: #('Reports').
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: previous.
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Decimal' 'Invoices').
	self assert: (self pinIn: resolved for: 'Decimal') requiredBy equals: #('Invoices').
	self assert: (self pinIn: resolved for: 'Invoices') requiredBy equals: #('App')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRequiredByIdentityLikeTheProjectNameIsNotDirect [
	"Grail depends on Foo, which depends on another repository whose identity is grail, which requires Bar. Bar lists grail, a pin, not the top-level project Grail, so the lock still holds for Grail's dependencies"

	| source topLevel resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Foo' version: '1.0.0' commit: 'foo100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/other/grail.git' #exact '1.0.0')) };
		addIdentity: 'grail' version: '1.0.0' commit: 'gra100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Bar.git' #exact '1.0.0')) };
		addIdentity: 'Bar' version: '1.0.0' commit: 'bar100' dependencies: #();
		yourself.
	topLevel := { (self dependencyFrom: #(#url 'https://example.com/Foo.git' #exact '1.0.0')) }.
	resolved := (self resolverOn: source)
		projectName: 'Grail';
		resolve: topLevel previous: nil.
	self assert: (self pinIn: resolved for: 'Foo') requiredBy equals: #('Grail').
	self assert: (self pinIn: resolved for: 'grail') requiredBy equals: #('Foo').
	self assert: (self pinIn: resolved for: 'Bar') requiredBy equals: #('grail').
	self assert: (resolved isSatisfiedBy: topLevel of: 'Grail')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testRequiredByLocalAndOverridePins [
	"A #localPath pin lists who requires it too, as does what it declares; a top-level override is still listed as required by the dependency it overrides for"

	| source resolved |
	source := self sourceWhereInvoicesNeedsMoney.
	source
		addIdentity: 'Money' localDependencies: { (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #exact '2.0.0')) };
		addIdentity: 'Decimal' version: '2.0.0' commit: 'dec200' dependencies: #().
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#localPath '../Money')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (self pinIn: resolved for: 'Money') isLocal.
	self assert: (self pinIn: resolved for: 'Money') requiredBy equals: #('App' 'Invoices').
	self assert: (self pinIn: resolved for: 'Decimal') requiredBy equals: #('Money').
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (self pinIn: resolved for: 'Money') requiredBy equals: #('App' 'Invoices')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testResolveNeedsProjectName [
	"The pins of the top-level dependencies list the top-level project by name, so a resolve without one is an error"

	| source description |
	source := RwFakeDependencySource new
		addIdentity: 'Money' version: '1.0.0' commit: 'mon100' dependencies: #();
		yourself.
	description := self
		descriptionOfErrorIn: [ 
			(RwDependencyResolver source: source)
				resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.0.0')) }
				previous: nil ].
	self assert: description notNil.
	self assert: (description includesString: 'top-level project')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testSharedExactGivesOnePin [

	| source resolved |
	source := RwFakeDependencySource new
		addIdentity: 'Invoices' version: '1.0.0' commit: 'inv100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.5.0')) };
		addIdentity: 'Reports' version: '1.0.0' commit: 'rep100' dependencies: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '1.5.0')) };
		addIdentity: 'Money' version: '1.5.0' commit: 'mon150' dependencies: #();
		yourself.
	resolved := (self resolverOn: source)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')). (self dependencyFrom: #(#url 'https://example.com/Reports.git' #exact '1.0.0')) }
		previous: nil.
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Invoices' 'Money' 'Reports').
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon150'

]

{ #category : 'tests' }
RwDependencyResolverTest >> testTopLevelBranchOverridesTransitive [
	"The top level may override what a dependency it uses needs"

	| resolved money |
	resolved := (self resolverOn: self sourceWhereInvoicesNeedsMoney)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	money := self pinIn: resolved for: 'Money'.
	self assert: money branch equals: 'main'.
	self assert: money commit equals: 'mon2'.
	self assert: money version isNil.
	self assert: money requiredBy equals: #('App' 'Invoices').
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Invoices' 'Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testTopLevelCommitOverridesTransitive [
	"The top level may override what a dependency it uses needs"

	| resolved money |
	resolved := (self resolverOn: self sourceWhereInvoicesNeedsMoney)
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #commit 'mon2')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	money := self pinIn: resolved for: 'Money'.
	self assert: money commit equals: 'mon2'.
	self assert: money version isNil.
	self assert: money requiredBy equals: #('App' 'Invoices').
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Invoices' 'Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testTopLevelExactDisagreeingWithTransitiveConflicts [
	"Only #branch, #commit and #localPath override: a top-level version requirement must agree"

	| explanation |
	explanation := self
		explanationOfConflictIn: [ 
			(self resolverOn: self sourceWhereInvoicesNeedsMoney)
				resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #exact '2.5.0')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
				previous: nil ].
	self assert: explanation notNil.
	#('Money' 'Invoices' '1.5.0' '2.5.0') do: [ :each | self assert: (explanation includesString: each) ]

]

{ #category : 'tests' }
RwDependencyResolverTest >> testTopLevelLocalPathOverridesTransitive [
	"The top level may override what a dependency it uses needs"

	| resolved money |
	resolved := (self resolverOn: self sourceWhereInvoicesNeedsMoney)
		resolve: { (self dependencyFrom: #(#localPath '../Money')). (self dependencyFrom: #(#url 'https://example.com/Invoices.git' #exact '1.0.0')) }
		previous: nil.
	money := self pinIn: resolved for: 'Money'.
	self assert: money isLocal.
	self assert: money localPath equals: '../Money'.
	self assert: money requiredBy equals: #('App' 'Invoices').
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Invoices' 'Money')

]

{ #category : 'tests' }
RwDependencyResolverTest >> testUpdateDropsPin [

	| previous resolved |
	previous := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'https://example.com/Money.git' #branch 'main' #commit 'mon1'));
		addPin: (self pinFrom: #(#identity 'Decimal' #url 'https://example.com/Decimal.git' #branch 'main' #commit 'dec1'));
		yourself.
	resolved := (self resolverOn: self sourceWithBranches)
		update: #('money');
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #branch 'main')) }
			previous: previous.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon2'.
	self assert: (self pinIn: resolved for: 'Decimal') commit equals: 'dec1'.
	resolved := (self resolverOn: self sourceWithBranches)
		update: nil;
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')). (self dependencyFrom: #(#url 'https://example.com/Decimal.git' #branch 'main')) }
			previous: previous.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon2'.
	self assert: (self pinIn: resolved for: 'Decimal') commit equals: 'dec2'

]

{ #category : 'tests' }
RwDependencyResolverTest >> testUpdateUnknownIdentityIsAnError [
	"Updating an identity that is neither declared nor locked is a mistake, most likely a misspelling"

	| previous description resolved |
	previous := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Decimal' #url 'https://example.com/Decimal.git' #branch 'main' #commit 'dec1'));
		yourself.
	description := self
		descriptionOfErrorIn: [ 
			(self resolverOn: self sourceWithBranches)
				update: #('Mony');
				resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')) } previous: previous ].
	self assert: description notNil.
	self assert: (description includesString: 'Mony').
	resolved := (self resolverOn: self sourceWithBranches)
		update: #('Money' 'Decimal');
		resolve: { (self dependencyFrom: #(#url 'https://example.com/Money.git' #branch 'main')) } previous: previous.
	self assert: (self pinIn: resolved for: 'Money') commit equals: 'mon2'

]

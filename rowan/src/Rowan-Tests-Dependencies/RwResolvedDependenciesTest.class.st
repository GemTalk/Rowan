"
Tests for RwResolvedDependencies and RwDependencyPin: the lock file rowan/resolved.ston, written sorted by identity, and the check that it still satisfies the dependencies of a project.
"
Class {
	#name : 'RwResolvedDependenciesTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwResolvedDependenciesTest >> dependencyFrom: pairs [
	"pairs is an Array of key, value, key, value ..."

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwResolvedDependenciesTest >> lockFileDirectory [

	^ RwAbstractV2Test _testRowanProjectsSandbox / 'RwResolvedDependenciesTest'

]

{ #category : 'private' }
RwResolvedDependenciesTest >> pinFrom: pairs [

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwDependencyPin fromSpec: spec

]

{ #category : 'private' }
RwResolvedDependenciesTest >> resolvedWithMoneyAndHttpClient [

	^ RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'https://github.com/acme/Money.git' #version '1.5.0' #commit 'aaa111' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'HttpClient' #localPath '../HttpClient' #requiredBy #('App')));
		yourself

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testDuplicateIdentityIsAnError [

	| resolved file |
	resolved := RwResolvedDependencies new.
	resolved addPin: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.0.0' #commit 'a')).
	self
		should: [ resolved addPin: (self pinFrom: #(#identity 'money' #url 'u/money.git' #version '1.1.0' #commit 'b')) ]
		raise: Error.
	file := self lockFileDirectory / 'duplicate.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	file
		writeStreamDo: [ :stream | 
			stream
				truncate;
				nextPutAll:
						'RwResolvedDependencies { #pins : [ { #identity : ''Money'', #url : ''u/Money.git'', #version : ''1.0.0'', #commit : ''a'' }, { #identity : ''MONEY'', #url : ''u/Money.git'', #version : ''1.0.0'', #commit : ''a'' } ] }' ].
	self should: [ RwResolvedDependencies readFrom: file ] raise: Error ]
		ensure: [ self lockFileDirectory ensureDeleteAll ]

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testLocalPinRoundTrip [

	| file copy contents |
	file := self lockFileDirectory / 'resolved.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	self resolvedWithMoneyAndHttpClient writeTo: file.
	contents := file readStreamDo: [ :stream | stream contents ].
	copy := RwResolvedDependencies readFrom: file ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: (contents indexOfSubCollection: 'localPath') > 0.
	self assert: (copy pinFor: 'HttpClient') isLocal.
	self assert: (copy pinFor: 'HttpClient') version isNil.
	self assert: (copy pinFor: 'HttpClient') commit isNil.
	self deny: (copy pinFor: 'Money') isLocal

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testMissingFileReadsAsEmpty [

	| resolved |
	resolved := RwResolvedDependencies readFrom: self lockFileDirectory / 'noSuchFile.ston'.
	self assert: resolved pins isEmpty.
	self assert: (resolved pinFor: 'Money') isNil

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testPinAccessors [

	| pin local |
	pin := self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'aaa111').
	self assert: pin identity equals: 'Money'.
	self assert: pin url equals: 'u/Money.git'.
	self assert: pin version equals: '1.5.0'.
	self assert: pin commit equals: 'aaa111'.
	self assert: pin localPath isNil.
	self deny: pin isLocal.
	local := self pinFrom: #(#identity 'HttpClient' #localPath '../HttpClient').
	self assert: local localPath equals: '../HttpClient'.
	self assert: local version isNil.
	self assert: local commit isNil.
	self assert: local isLocal

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testPinForIgnoresCase [

	| resolved |
	resolved := self resolvedWithMoneyAndHttpClient.
	self assert: (resolved pinFor: 'MONEY') identity equals: 'Money'.
	self assert: (resolved pinFor: 'httpclient') identity equals: 'HttpClient'.
	self assert: (resolved pinFor: 'Other') isNil

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testPinRequiredByIsSortedLastAndRoundTrips [
	"#requiredBy is written last, its names sorted without regard to case and without duplicates; a pin without it lists no one"

	| pin local file copy |
	pin := self pinFrom: #(#identity 'WebGS' #url 'u/WebGS.git' #version '1.7.0' #commit 'ccc333' #requiredBy #('Tidewater' 'loupe' 'Tidewater')).
	self assert: pin requiredBy equals: #('loupe' 'Tidewater').
	self assert: pin asSpec keys asArray equals: #(#identity #url #version #commit #requiredBy).
	self assert: (pin asSpec at: #requiredBy) equals: #('loupe' 'Tidewater').
	local := self pinFrom: #(#identity 'HttpClient' #localPath '../HttpClient' #requiredBy #('Loupe')).
	self assert: local asSpec keys asArray equals: #(#identity #localPath #requiredBy).
	self assert: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'aaa111')) requiredBy equals: #().
	file := self lockFileDirectory / 'resolved.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	(RwResolvedDependencies new
		addPin: pin;
		addPin: local;
		yourself) writeTo: file.
	copy := RwResolvedDependencies readFrom: file ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: (copy pinFor: 'WebGS') requiredBy equals: #('loupe' 'Tidewater').
	self assert: (copy pinFor: 'HttpClient') requiredBy equals: #('Loupe')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testPinSatisfies [

	| remote branch commit local |
	remote := self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'aaa111').
	self assert: (remote satisfies: (self dependencyFrom: #(#url 'u/Money.git' #exact '1.5.0'))).
	self deny: (remote satisfies: (self dependencyFrom: #(#url 'u/Money.git' #exact '1.6.0'))).
	self deny: (remote satisfies: (self dependencyFrom: #(#url 'u/Other/Money.git' #exact '1.5.0'))).
	self deny: (remote satisfies: (self dependencyFrom: #(#localPath '../Money'))).
	branch := self pinFrom: #(#identity 'Money' #url 'u/Money.git' #branch 'main' #commit 'bbb222').
	self assert: (branch satisfies: (self dependencyFrom: #(#url 'u/Money.git' #branch 'main'))).
	self deny: (branch satisfies: (self dependencyFrom: #(#url 'u/Money.git' #branch 'develop'))).
	commit := self pinFrom: #(#identity 'Money' #url 'u/Money.git' #commit 'ccc333').
	self assert: (commit satisfies: (self dependencyFrom: #(#url 'u/Money.git' #commit 'ccc333'))).
	self deny: (commit satisfies: (self dependencyFrom: #(#url 'u/Money.git' #commit 'ddd444'))).
	local := self pinFrom: #(#identity 'Money' #localPath '../Money').
	self assert: (local satisfies: (self dependencyFrom: #(#localPath '../Money'))).
	self deny: (local satisfies: (self dependencyFrom: #(#localPath '../Money2'))).
	self deny: (local satisfies: (self dependencyFrom: #(#url 'u/Money.git' #exact '1.5.0')))

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testReadByAnyUser [
	"A user whose symbol list does not hold Rowan's own classes (DataCurator, say) reads a lock file too: run this test as such a user as well"

	| file copy description |
	file := self lockFileDirectory / 'resolved.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	self resolvedWithMoneyAndHttpClient writeTo: file.
	[ copy := RwResolvedDependencies readFrom: file ]
		on: Error
		do: [ :ex | description := ex description ] ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: description equals: nil.
	self assert: (copy pinFor: 'Money') commit equals: 'aaa111'

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testReadStringKeys [

	| resolved file |
	file := self lockFileDirectory / 'stringKeys.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	file
		writeStreamDo: [ :stream | 
			stream
				truncate;
				nextPutAll:
						'RwResolvedDependencies { ''pins'' : [ { ''identity'' : ''Money'', ''url'' : ''u/Money.git'', ''version'' : ''1.0.0'', ''commit'' : ''a'' } ] }' ].
	resolved := RwResolvedDependencies readFrom: file ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: resolved pins size equals: 1.
	self assert: (resolved pinFor: 'Money') version equals: '1.0.0'

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testReadUnsortedFile [

	| resolved file |
	file := self lockFileDirectory / 'unsorted.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	file
		writeStreamDo: [ :stream | 
			stream
				truncate;
				nextPutAll:
						'RwResolvedDependencies {
	#pins : [
		{ #identity : ''Zeta'', #url : ''https://github.com/acme/Zeta.git'', #version : ''3.0.0'', #commit : ''zzz'' },
		{ #identity : ''Local'', #localPath : ''../Local'' },
		{ #identity : ''alpha'', #url : ''https://github.com/acme/alpha.git'', #version : ''1.0.0'', #commit : ''aaa'' }
	]
}' ].
	resolved := RwResolvedDependencies readFrom: file ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('alpha' 'Local' 'Zeta').
	self assert: (resolved pinFor: 'Zeta') version equals: '3.0.0'.
	self assert: (resolved pinFor: 'Zeta') commit equals: 'zzz'.
	self assert: (resolved pinFor: 'Local') isLocal.
	self assert: (resolved pinFor: 'Local') localPath equals: '../Local'

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testRoundTripIsSorted [

	| resolved file first second copy |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'https://github.com/acme/Money.git' #version '1.5.0' #commit 'aaa111'));
		addPin: (self pinFrom: #(#identity 'Aardvark' #url 'https://github.com/acme/Aardvark.git' #version '0.2.0' #commit 'bbb222'));
		yourself.
	self assert: (resolved pins collect: [ :each | each identity ]) asArray equals: #('Aardvark' 'Money').
	file := self lockFileDirectory / 'resolved.ston'.
	self lockFileDirectory ensureDeleteAll.
	[ 
	self lockFileDirectory ensureCreateDirectory.
	resolved writeTo: file.
	first := file readStreamDo: [ :stream | stream contents ].
	copy := RwResolvedDependencies readFrom: file.
	copy writeTo: file.
	second := file readStreamDo: [ :stream | stream contents ] ]
		ensure: [ self lockFileDirectory ensureDeleteAll ].
	self assert: first equals: second.
	self assert: (first indexOfSubCollection: 'RwResolvedDependencies') > 0.
	self assert: (first indexOfSubCollection: 'Aardvark') < (first indexOfSubCollection: 'Money').
	self assert: (first indexOfSubCollection: 'localPath') equals: 0.
	self assert: (copy pins collect: [ :each | each identity ]) asArray equals: #('Aardvark' 'Money').
	self assert: (copy pinFor: 'Money') commit equals: 'aaa111'.
	self assert: (copy pinFor: 'Money') version equals: '1.5.0'

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedBy [

	| resolved money local |
	resolved := self resolvedWithMoneyAndHttpClient.
	money := self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '1.2.0').
	local := self dependencyFrom: #(#localPath '../HttpClient').
	self assert: (resolved isSatisfiedBy: {money. local} of: 'App').
	"a dependency was added"
	self deny: (resolved isSatisfiedBy: {money. local. (self dependencyFrom: #(#url 'u/Other.git' #from '1.0.0'))} of: 'App').
	"the requirement no longer allows the pinned version"
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'https://github.com/acme/Money.git' #from '2.0.0')). local} of: 'App').
	"a top-level dependency was removed"
	self deny: (resolved isSatisfiedBy: {money} of: 'App').
	self deny: (resolved isSatisfiedBy: #() of: 'App')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByBranchChange [

	| resolved |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Branchy' #url 'u/Branchy.git' #branch 'main' #commit 'ccc333' #requiredBy #('App')));
		yourself.
	self assert: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'u/Branchy.git' #branch 'develop'))} of: 'App').
	self assert: ((resolved pinFor: 'Branchy') branch) equals: 'main'

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByBranchCommitAndTransitivePins [

	| resolved branch commit |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Branchy' #url 'u/Branchy.git' #branch 'main' #commit 'ccc333' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'Pinned' #url 'u/Pinned.git' #commit 'ddd444' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'Deep' #url 'u/Deep.git' #version '1.0.0' #commit 'eee555' #requiredBy #('Branchy')));
		yourself.
	branch := self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main').
	commit := self dependencyFrom: #(#url 'u/Pinned.git' #commit 'ddd444').
	self assert: (resolved isSatisfiedBy: {branch. commit} of: 'App').
	self deny: (resolved isSatisfiedBy: {branch. (self dependencyFrom: #(#url 'u/Pinned.git' #commit 'fff666'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {commit. (self dependencyFrom: #(#url 'u/Branchy.git' #from '1.0.0'))} of: 'App').
	"Deep is a transitive pin, so no top-level dependency has to name it"
	self assert: (resolved isSatisfiedBy: {branch. commit} of: 'App').
	self assert: (resolved pinFor: 'Deep') requiredBy equals: #('Branchy')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByChecksRequiredBy [
	"A top-level dependency's pin must list the top-level project, and a lock written before #requiredBy (with #transitive) no longer holds, so it is resolved again"

	| resolved invoices money old |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Invoices' #url 'u/Invoices.git' #version '1.0.0' #commit 'aaa111' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'bbb222' #requiredBy #('Invoices')));
		yourself.
	invoices := self dependencyFrom: #(#url 'u/Invoices.git' #from '1.0.0').
	money := self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0').
	self assert: (resolved isSatisfiedBy: {invoices} of: 'App').
	self assert: (resolved isSatisfiedBy: {invoices} of: 'app').
	"Money is now a top-level dependency too, which the lock does not say"
	self deny: (resolved isSatisfiedBy: {invoices. money} of: 'App').
	"another project's lock"
	self deny: (resolved isSatisfiedBy: {invoices} of: 'Other').
	old := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Invoices' #url 'u/Invoices.git' #version '1.0.0' #commit 'aaa111'));
		addPin: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'bbb222' #transitive true));
		yourself.
	self deny: (old isSatisfiedBy: {invoices} of: 'App')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByLocalPathChange [

	| resolved |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'HttpClient' #localPath '../HttpClient' #requiredBy #('App')));
		yourself.
	self assert: (resolved isSatisfiedBy: {(self dependencyFrom: #(#localPath '../HttpClient'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#localPath '../other/HttpClient'))} of: 'App')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByLocalVersusRemote [

	| local remote |
	local := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #localPath '../Money' #requiredBy #('App')));
		yourself.
	remote := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'a' #requiredBy #('App')));
		yourself.
	self deny: (local isSatisfiedBy: {(self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0'))} of: 'App').
	self deny: (remote isSatisfiedBy: {(self dependencyFrom: #(#localPath '../Money'))} of: 'App')

]

{ #category : 'tests' }
RwResolvedDependenciesTest >> testSatisfiedByUrlChange [

	| resolved |
	resolved := RwResolvedDependencies new
		addPin: (self pinFrom: #(#identity 'Money' #url 'u/Money.git' #version '1.5.0' #commit 'a' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'Pinned' #url 'u/Pinned.git' #commit 'ddd' #requiredBy #('App')));
		addPin: (self pinFrom: #(#identity 'Branchy' #url 'u/Branchy.git' #branch 'main' #commit 'ccc' #requiredBy #('App')));
		yourself.
	self
		assert:
			(resolved
				isSatisfiedBy:
					{(self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0')).
					(self dependencyFrom: #(#url 'u/Pinned.git' #commit 'ddd')).
					(self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'v/Money.git' #from '1.0.0')). (self dependencyFrom: #(#url 'u/Pinned.git' #commit 'ddd')). (self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0')). (self dependencyFrom: #(#url 'v/Pinned.git' #commit 'ddd')). (self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'u/Money.git' #from '1.0.0')). (self dependencyFrom: #(#url 'u/Pinned.git' #commit 'ddd')). (self dependencyFrom: #(#url 'v/Branchy.git' #branch 'main'))} of: 'App').
	self deny: (resolved isSatisfiedBy: {(self dependencyFrom: #(#url 'U/Money.git' #from '1.0.0')). (self dependencyFrom: #(#url 'u/Pinned.git' #commit 'ddd')). (self dependencyFrom: #(#url 'u/Branchy.git' #branch 'main'))} of: 'App')

]

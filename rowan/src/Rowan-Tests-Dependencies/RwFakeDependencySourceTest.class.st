"
Tests for RwFakeDependencySource, the in-memory dependency source that resolver tests use in place of git.
"
Class {
	#name : 'RwFakeDependencySourceTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwFakeDependencySourceTest >> dependencyFrom: pairs [
	"pairs is an Array of key, value, key, value ..."

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'tests' }
RwFakeDependencySourceTest >> testFakeAnswersLocalDependencies [
	"A local dependency has no commits: its own dependencies are asked for with a nil commit"

	| source local |
	source := RwFakeDependencySource new.
	source addIdentity: 'Money' localDependencies: { (self dependencyFrom: #(#url 'u/HttpClient.git' #exact '2.0.0')) }.
	local := self dependencyFrom: #(#localPath '../Money').
	self
		assert: ((source projectDependenciesFor: local commit: nil) collect: [ :each | each identity ]) asArray
		equals: #('HttpClient').
	self
		assert: (source projectDependenciesFor: (self dependencyFrom: #(#localPath '../Decimal')) commit: nil) asArray
		equals: #()

]

{ #category : 'tests' }
RwFakeDependencySourceTest >> testFakeAnswersTable [

	| source money versions |
	source := RwFakeDependencySource new.
	source
		addIdentity: 'Money' version: '1.1.0' commit: 'bbb222' dependencies: { (self dependencyFrom: #(#url 'u/HttpClient.git' #from '2.0.0')) };
		addIdentity: 'Money' version: '1.0.0' commit: 'aaa111' dependencies: #();
		addIdentity: 'Money' ref: 'main' commit: 'ccc333' dependencies: { (Dictionary new at: #url put: 'u/Json.git'; at: #from put: '1.0.0'; yourself) }.
	money := self dependencyFrom: #(#url 'https://example.com/acme/money.git' #from '1.0.0').
	versions := source versionsFor: money.
	self assert: (versions collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0').
	self assert: (versions collect: [ :pair | pair last ]) asArray equals: #('aaa111' 'bbb222').
	self assert: (source commitFor: money ref: 'main') equals: 'ccc333'.
	self assert: (source commitFor: money ref: '1.1.0') equals: 'bbb222'.
	self assert: (source commitFor: money ref: 'aaa111') equals: 'aaa111'.
	self should: [ source commitFor: money ref: 'nonexistent' ] raise: Error.
	self assert: (source projectDependenciesFor: money commit: 'aaa111') asArray equals: #().
	self
		assert: ((source projectDependenciesFor: money commit: 'bbb222') collect: [ :each | each identity ]) asArray
		equals: #('HttpClient').
	self
		assert: ((source projectDependenciesFor: money commit: 'ccc333') collect: [ :each | each identity ]) asArray
		equals: #('Json').
	self should: [ source projectDependenciesFor: money commit: 'ddd444' ] raise: Error.
	self
		assert: (source checkoutFor: money commit: 'bbb222') pathString
		equals: (source checkoutRoot / 'money-bbb222') pathString.
	self assert: (source versionsFor: (self dependencyFrom: #(#url 'u/Unknown.git' #from '1.0.0'))) asArray equals: #()

]

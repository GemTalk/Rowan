"
Tests for RwGitDependencySource, against bare git repositories built in the test sandbox: a project Money tagged 1.0.0, v1.1.0 (annotated), archive/x and latest, whose project.ston names different dependencies at each tag. No network is used; everything is removed in tearDown.
"
Class {
	#name : 'RwGitDependencySourceTest',
	#superclass : 'TestCase',
	#instVars : [
		'sandbox',
		'source',
		'commit100',
		'commit110',
		'commitLatest'
	],
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'private' }
RwGitDependencySourceTest >> dependencyFrom: pairs [
	"pairs is an Array of key, value, key, value ..."

	| spec |
	spec := Dictionary new.
	1 to: pairs size by: 2 do: [ :i | spec at: (pairs at: i) put: (pairs at: i + 1) ].
	^ RwProjectDependency fromSpec: spec

]

{ #category : 'private' }
RwGitDependencySourceTest >> errorDescriptionOf: aBlock [
	"Answer the description of the Error aBlock signals; fail if it signals none"

	aBlock on: Error do: [ :ex | ^ ex description ].
	self assert: false description: 'Expected an Error'

]

{ #category : 'private' }
RwGitDependencySourceTest >> git: argsString in: aDirectory [

	^ Rowan gitTools performOnServer: 'set -e; cd ' , aDirectory pathString , '; git ' , argsString

]

{ #category : 'private' }
RwGitDependencySourceTest >> money [

	^ self dependencyFrom: { #url. (sandbox / 'remotes' / 'Money.git') pathString. #from. '1.0.0' }

]

{ #category : 'private' }
RwGitDependencySourceTest >> projectSpecWithDependencies: dependenciesString [

	^ 'RwProjectSpecificationV2 {
	#specName : ''project'',
	#projectSpecPath : ''rowan'',
	#componentsPath : ''rowan/components'',
	#packagesPath : ''rowan/src'',
	#projectsPath : ''rowan/projects'',
	#specsPath : ''rowan/specs'',
	#packageFormat : ''tonel'',
	#dependencies : [ ' , dependenciesString
		,
			' ]
}'

]

{ #category : 'private' }
RwGitDependencySourceTest >> pushToRemote: aString [
	"Commit the spec aString as project.ston in work/Money and push it to the bare remote as the branch broken; answer the commit"

	| work |
	work := sandbox / 'work' / 'Money'.
	self write: aString to: work / 'project.ston'.
	self git: 'add -A; git commit -q -m broken; git push -q -f ' , (sandbox / 'remotes' / 'Money.git') pathString , ' HEAD:refs/heads/broken' in: work.
	^ self revParse: 'HEAD' in: work

]

{ #category : 'private' }
RwGitDependencySourceTest >> revParse: aString in: aDirectory [

	^ (self git: 'rev-parse ' , aString in: aDirectory) trimBoth

]

{ #category : 'running' }
RwGitDependencySourceTest >> setUp [
	"Build work/Money with a project.ston at each tag, and its bare clone remotes/Money.git"

	| work |
	super setUp.
	sandbox := RwAbstractV2Test _testRowanProjectsSandbox / 'RwGitDependencySourceTest'.
	sandbox ensureDeleteAll.
	work := sandbox / 'work' / 'Money'.
	(work / 'rowan') ensureCreateDirectory.
	(sandbox / 'remotes') ensureCreateDirectory.
	(sandbox / 'home') ensureCreateDirectory.
	self git: 'init -q' in: work.
	self git: 'symbolic-ref HEAD refs/heads/trunk' in: work.
	self
		git:
			'config user.name RowanTest; git config user.email rowan@example.com; git config commit.gpgsign false; git config tag.gpgsign false'
		in: work.
	self
		write: (self projectSpecWithDependencies: '{ #url : ''https://example.com/acme/HttpClient.git'', #from : ''1.0.0'' }')
		to: work / 'rowan' / 'project.ston'.
	self git: 'add -A; git commit -q -m one; git tag 1.0.0' in: work.
	commit100 := self revParse: 'HEAD' in: work.
	self
		write:
			(self
				projectSpecWithDependencies:
					'{ #url : ''https://example.com/acme/HttpClient.git'', #from : ''2.0.0'' }, { #url : ''https://example.com/acme/Json.git'', #from : ''1.0.0'' }')
		to: work / 'rowan' / 'project.ston'.
	self git: 'add -A; git commit -q -m two; git tag -a v1.1.0 -m release' in: work.
	commit110 := self revParse: 'HEAD' in: work.
	self git: 'mv rowan/project.ston project.ston' in: work.
	self
		write: (self projectSpecWithDependencies: '{ #url : ''https://example.com/acme/Json.git'', #from : ''1.0.0'' }')
		to: work / 'project.ston'.
	self git: 'add -A; git commit -q -m three; git tag archive/x; git tag latest' in: work.
	commitLatest := self revParse: 'HEAD' in: work.
	self git: 'clone -q --bare ' , work pathString , ' Money.git' in: sandbox / 'remotes'.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		projectRoot: sandbox / 'top';
		yourself

]

{ #category : 'running' }
RwGitDependencySourceTest >> tearDown [

	sandbox ifNotNil: [ sandbox ensureDeleteAll ].
	super tearDown

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testCheckoutIsExactCommit [

	| checkout contents |
	checkout := source checkoutFor: self money commit: commit100.
	self
		assert: checkout pathString
		equals: (sandbox / 'home' / '.rowan-dependencies' / 'checkouts' / ('Money-' , (commit100 copyFrom: 1 to: 12))) pathString.
	self assert: (source repositoryDirectoryFor: self money) isDirectory.
	self assert: (self revParse: 'HEAD' in: checkout) equals: commit100.
	contents := (checkout / 'rowan' / 'project.ston') readStreamDo: [ :stream | stream contents ].
	self assert: (contents indexOfSubCollection: 'HttpClient') > 0.
	self assert: (contents indexOfSubCollection: 'Json') equals: 0.
	self assert: (self git: 'status --porcelain' in: checkout) trimBoth equals: ''.
	self assert: (source checkoutFor: self money commit: commit100) pathString equals: checkout pathString.
	self assert: (self revParse: 'HEAD' in: (source checkoutFor: self money commit: commit110)) equals: commit110

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testCheckoutWithEditsIsRefused [
	"A cached checkout with local changes is neither loaded nor discarded"

	| checkout description |
	checkout := source checkoutFor: self money commit: commit100.
	self write: 'edited' to: checkout / 'rowan' / 'project.ston'.
	description := self errorDescriptionOf: [ source checkoutFor: self money commit: commit100 ].
	self assert: (description indexOfSubCollection: 'Money') > 0.
	self assert: (description indexOfSubCollection: checkout pathString) > 0.
	self assert: ((checkout / 'rowan' / 'project.ston') readStreamDo: [ :stream | stream contents ]) equals: 'edited'

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testCommitForRef [

	self assert: (source commitFor: self money ref: 'trunk') equals: commitLatest.
	self assert: (source commitFor: self money ref: 'v1.1.0') equals: commit110.
	self assert: (source commitFor: self money ref: (commit100 copyFrom: 1 to: 10)) equals: commit100.
	self should: [ source commitFor: self money ref: 'nonexistent' ] raise: Error

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testCorruptCacheRepositoryIsRecovered [
	"A cached bare clone that is not a repository (after an interrupted clone, say) is cloned again. One that is, is fetched."

	| repository |
	repository := source repositoryDirectoryFor: self money.
	self write: 'not a repository' to: repository / 'HEAD'.
	self assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0').
	self git: 'tag 1.2.0 ' , commitLatest in: sandbox / 'remotes' / 'Money.git'.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		yourself.
	self
		assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray
		equals: #('1.0.0' '1.1.0' '1.2.0')

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testDevelopersCloneUntouched [
	"A developer's own clone under ROWAN_PROJECTS_HOME, with a local change, is neither read nor changed"

	| clone state before |
	self git: 'clone -q ' , (sandbox / 'remotes' / 'Money.git') pathString , ' Money' in: sandbox / 'home'.
	clone := sandbox / 'home' / 'Money'.
	self git: 'checkout -q 1.0.0' in: clone.
	self write: 'local change' to: clone / 'NOTES'.
	state := [
	{(self git: 'rev-parse HEAD' in: clone).
	(self git: 'status --porcelain' in: clone).
	(self git: 'for-each-ref' in: clone).
	(self git: 'worktree list --porcelain' in: clone).
	(self git: 'config --list --local' in: clone).
	((clone / 'NOTES') readStreamDo: [ :stream | stream contents ])} ].
	before := state value.
	source versionsFor: self money.
	source checkoutFor: self money commit: commit110.
	source projectDependenciesFor: self money commit: commitLatest.
	self assert: state value equals: before

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testDuplicateVersionTags [
	"Two tags for one version answer one pair when they tag the same commit, and are an error when they do not"

	| remote description |
	remote := sandbox / 'remotes' / 'Money.git'.
	self git: 'tag v1.0.0 ' , commit100 in: remote.
	self
		assert: (source versionsFor: self money) asArray
		equals: { { (RwVersionRequirement versionFromTag: '1.0.0'). commit100 }. { (RwVersionRequirement versionFromTag: '1.1.0'). commit110 } }.
	self git: 'tag 1.1.0 ' , commitLatest in: remote.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		yourself.
	description := self errorDescriptionOf: [ source versionsFor: self money ].
	{ 'Money'. '1.1.0 '. 'v1.1.0'. commit110. commitLatest }
		do: [ :each | self assert: (description indexOfSubCollection: each) > 0 description: each , ' in ' , description ]

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testHoldsItsCheckoutsOnly [
	"A project loaded from a directory the source checked out is a dependency, whatever else is known of it"

	| checkout |
	checkout := source checkoutFor: self money commit: commit100.
	self assert: (source holdsCheckout: checkout).
	self assert: (source holdsCheckout: checkout pathString).
	self deny: (source holdsCheckout: sandbox / 'home').
	self deny: (source holdsCheckout: sandbox / 'home' / '.rowan-dependencies' / 'checkouts-other' / 'Money').
	self deny: (source holdsCheckout: sandbox / 'HttpClient')

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testLocalPathIsRelativeToProjectRoot [

	| local absolute |
	self
		write: (self projectSpecWithDependencies: '{ #url : ''https://example.com/acme/Json.git'', #from : ''1.0.0'' }')
		to: sandbox / 'HttpClient' / 'rowan' / 'project.ston'.
	local := self dependencyFrom: #(#localPath '../HttpClient').
	self assert: (source checkoutFor: local commit: nil) pathString equals: (sandbox / 'HttpClient') pathString.
	self
		assert: ((source projectDependenciesFor: local commit: nil) collect: [ :each | each identity ]) asArray
		equals: #('Json').
	absolute := self dependencyFrom: { #localPath. (sandbox / 'HttpClient') pathString }.
	self assert: (source checkoutFor: absolute commit: nil) pathString equals: (sandbox / 'HttpClient') pathString.
	self deny: (sandbox / 'home' / '.rowan-dependencies') exists

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testOptionLikeUrlAndRefAreRefused [
	"Neither reaches git as an option: the url is refused when the dependency is read, the ref when it is asked for"

	| marker |
	marker := sandbox / 'pwned'.
	self
		should: [ 
			source versionsFor: (self dependencyFrom: { #url. '--upload-pack=touch ' , marker pathString. #from. '1.0.0' }) ]
		raise: Error.
	self deny: marker exists.
	self deny: (sandbox / 'home' / '.rowan-dependencies') exists.
	self should: [ source commitFor: self money ref: '-x' ] raise: Error.
	self should: [ source checkoutFor: self money commit: '--help' ] raise: Error.
	self should: [ source projectDependenciesFor: self money commit: '-x' ] raise: Error

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testProjectDependenciesAtTag [

	| at100 at110 atLatest |
	at100 := source projectDependenciesFor: self money commit: commit100.
	at110 := source projectDependenciesFor: self money commit: commit110.
	atLatest := source projectDependenciesFor: self money commit: commitLatest.
	self assert: (at100 collect: [ :each | each identity ]) asArray equals: #('HttpClient').
	self assert: at100 first requirement printString equals: (RwVersionRequirement fromDependencySpec: (Dictionary new at: #from put: '1.0.0'; yourself)) printString.
	self assert: (at110 collect: [ :each | each identity ]) asArray equals: #('HttpClient' 'Json').
	self assert: at110 first requirement printString equals: (RwVersionRequirement fromDependencySpec: (Dictionary new at: #from put: '2.0.0'; yourself)) printString.
	self assert: (atLatest collect: [ :each | each identity ]) asArray equals: #('Json')

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testTagDeletedUpstreamIsPruned [
	"A tag deleted upstream is no longer a version after the next fetch"

	self assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0').
	self git: 'tag -d 1.0.0' in: sandbox / 'remotes' / 'Money.git'.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		yourself.
	self assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray equals: #('1.1.0')

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testUnreachableUrlNamesDependency [

	| nowhere description |
	nowhere := self dependencyFrom: { #url. (sandbox / 'remotes' / 'Nowhere.git') pathString. #from. '1.0.0' }.
	description := self errorDescriptionOf: [ source versionsFor: nowhere ].
	self assert: (description indexOfSubCollection: 'Cannot fetch dependency Nowhere from ') > 0.
	self deny: (source repositoryDirectoryFor: nowhere) exists.
	self deny: ((source repositoryDirectoryFor: nowhere) parent / ((source repositoryDirectoryFor: nowhere) basename , '.tmp')) exists

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testUnreadableProjectSpecNamesDependencyAndCommit [

	| commit description |
	commit := self pushToRemote: 'RwProjectSpecificationV2 { #specName : '.
	description := self errorDescriptionOf: [ source projectDependenciesFor: self money commit: commit ].
	self assert: (description indexOfSubCollection: 'Cannot read project.ston of Money at ' , commit) > 0.
	commit := self pushToRemote: '''just a string'''.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		yourself.
	description := self errorDescriptionOf: [ source projectDependenciesFor: self money commit: commit ].
	self assert: (description indexOfSubCollection: 'Cannot read project.ston of Money at ' , commit) > 0

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testUrlsOfOneIdentityAreCachedApart [
	"A project and its fork have the same identity, but neither sees the other's tags, in one source or the next"

	| fork |
	(sandbox / 'forks') ensureCreateDirectory.
	self git: 'clone -q --bare ' , (sandbox / 'remotes' / 'Money.git') pathString , ' Money.git' in: sandbox / 'forks'.
	self git: 'tag 2.5.0 ' , commitLatest in: sandbox / 'forks' / 'Money.git'.
	fork := self dependencyFrom: { #url. (sandbox / 'forks' / 'Money.git') pathString. #from. '1.0.0' }.
	self assert: fork identity equals: self money identity.
	self
		assert: ((source versionsFor: fork) collect: [ :pair | pair first printString ]) asArray
		equals: #('1.0.0' '1.1.0' '2.5.0').
	self assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0').
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'home' / '.rowan-dependencies';
		yourself.
	self assert: ((source versionsFor: self money) collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0')

]

{ #category : 'tests' }
RwGitDependencySourceTest >> testVersionsIgnoreOtherTags [
	"Only 1.0.0 and v1.1.0 name versions; archive/x and latest are ignored. The annotated tag answers its commit."

	| versions |
	versions := source versionsFor: self money.
	self assert: (versions collect: [ :pair | pair first printString ]) asArray equals: #('1.0.0' '1.1.0').
	self assert: (versions collect: [ :pair | pair last ]) asArray equals: {commit100. commit110}

]

{ #category : 'private' }
RwGitDependencySourceTest >> write: aString to: aFileReference [

	aFileReference parent ensureCreateDirectory.
	aFileReference
		writeStreamDo: [ :stream |
			stream
				truncate;
				nextPutAll: aString ]

]

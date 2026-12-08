"
Tests for Rowan projectTools dependencies (RwPrjDependenciesTool), with the fixtures of RwDependencyLoadTest, where lib is also tagged 1.2.0 and 2.0.0. The top-level project is DepTestApp, given by its directory. The dependency source is answered from the sandbox, through a handler for RwDependencySourceNotification.
"
Class {
	#name : 'RwPrjDependenciesToolTest',
	#superclass : 'RwDependencyLoadTest',
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'testing' }
RwPrjDependenciesToolTest class >> shouldInheritSelectors [
	"The load tests run in RwDependencyLoadTest only"

	^ false

]

{ #category : 'private' }
RwPrjDependenciesToolTest >> appDependencyOnLibFrom100 [
	"DepTestApp depends on lib #from 1.0.0, which allows 1.2.0 but not 2.0.0"

	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #()

]

{ #category : 'private' }
RwPrjDependenciesToolTest >> projectFile [

	^ self appDirectory / 'rowan' / 'project.ston'

]

{ #category : 'private' }
RwPrjDependenciesToolTest >> publishLibVersion: aString [
	"Commit lib at the version aString, tag it aString, and push the tag to its remote"

	| work |
	work := sandbox / 'work' / 'lib'.
	self writePackage: 'DepTestLib-Core' className: 'DepTestLibCore' version: aString in: work.
	self commitAndTag: aString in: work.
	self git: 'fetch -q ''' , work pathString , ''' ''+refs/tags/*:refs/tags/*''' in: sandbox / 'remotes' / 'lib.git'

]

{ #category : 'running' }
RwPrjDependenciesToolTest >> setUp [

	| work |
	super setUp.
	work := sandbox / 'work' / 'lib'.
	self writePackage: 'DepTestLib-Core' className: 'DepTestLibCore' version: '1.2.0' in: work.
	self commitAndTag: '1.2.0' in: work.
	self writePackage: 'DepTestLib-Core' className: 'DepTestLibCore' version: '2.0.0' in: work.
	self commitAndTag: '2.0.0' in: work.
	self git: 'fetch -q ''' , work pathString , ''' ''+refs/tags/*:refs/tags/*''' in: sandbox / 'remotes' / 'lib.git'

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testAddWritesSpecAndLock [

	| changes lock |
	self writeAppDependencies: nil uses: #() projectNames: #().
	changes := self
		withTool: [ :tool |
			tool
				add: (self remote: 'lib')
				requirement:
					(Dictionary new
						at: #from put: '1.0.0';
						yourself)
				in: self appDirectory ].
	self
		assert: (RwSpecification fromFile: self projectFile pathString) dependencies asArray
		equals:
			{(RwProjectDependency
				fromSpec:
					(Dictionary new
						at: #url put: (self remote: 'lib');
						at: #from put: '1.0.0';
						yourself))}.
	lock := RwResolvedDependencies readFrom: self lockFile.
	self assert: (lock pins collect: [ :each | each identity ]) asArray equals: #('base' 'lib').
	self assert: (lock pinFor: 'lib') version equals: '1.2.0'.
	self assert: (lock pinFor: 'base') version equals: '1.0.0'.
	self
		assert: changes
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.2.0'}}

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testFailedAddLeavesSpecAndLockUnchanged [
	"No tag of mcp_server satisfies #from 9.0.0: the add signals the resolver's error, and leaves project.ston and the lock file byte for byte as they were"

	| projectContents lockContents description |
	self appDependencyOnLibFrom100.
	self writeLock.
	projectContents := self projectFile contents.
	lockContents := self lockFile contents.
	description := self
		errorDescriptionOf: [ 
			self
				withTool: [ :tool | 
					tool
						add: (self remote: 'mcp_server')
						requirement:
							(Dictionary new
								at: #from put: '9.0.0';
								yourself)
						in: self appDirectory ] ].
	self assert: (description includesString: 'mcp_server').
	self assert: self projectFile contents equals: projectContents.
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testLoadLoads [
	"The load uses the lock file, which pins lib 1.0.0 although 1.2.0 is allowed, and answers the dependencies it loaded"

	| changes |
	self appDependencyOnLibFrom100.
	self writeLock.
	changes := self withTool: [ :tool | tool loadIn: self appDirectory ].
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: ((self classNamed: 'DepTestBase') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self
		assert: changes
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.0.0'}}

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testOutdatedCountsPreReleasesOnlyWhenOptedIn [
	"lib is pinned at 2.0.0 and tagged 2.1.0-beta.1: pre-releases are opt-in, so it is not outdated. Once its requirement opts into 2.1.0's pre-releases and pins 2.1.0-beta.1, 2.1.0-beta.2 is newer, within the requirement and overall."

	| outdated |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''2.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self publishLibVersion: '2.1.0-beta.1'.
	self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'lib') version equals: '2.0.0'.
	outdated := self withTool: [ :tool | tool outdatedIn: self appDirectory ].
	self assert: outdated equals: #().
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''2.1.0-beta.1'' }'
		uses: #('lib')
		projectNames: #().
	self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'lib') version equals: '2.1.0-beta.1'.
	self publishLibVersion: '2.1.0-beta.2'.
	"a source fetches each repository once"
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'cache';
		yourself.
	outdated :=self withTool: [ :tool | tool outdatedIn: self appDirectory ].
	self assert: outdated equals: {{'lib'. '2.1.0-beta.1'. '2.1.0-beta.2'. '2.1.0-beta.2'}}

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testOutdatedNeedsNoLockForAProductDependency [
	"DepTestApp's only dependency is on Rowan, which the product ships and the lock file never pins: resolving writes no lock file, nothing is outdated, and listing writes nothing"

	| loaded within |
	loaded := Rowan version normalVersion.
	within := loaded first printString , '.' , (loaded at: 2) printString , '.0'.
	self
		writeAppDependencies:
			'{ #url : ''' , (sandbox / 'remotes' / 'Rowan.git') pathString , ''', #from : ''' , within , ''' }'
		uses: #()
		projectNames: #().
	self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self deny: self lockFile exists.
	self assert: (self withTool: [ :tool | tool outdatedIn: self appDirectory ]) equals: #().
	self deny: self lockFile exists

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testOutdatedNeedsNoLockWithoutDependencies [
	"DepTestApp declares no dependencies: resolving writes no lock file, nothing is outdated, and listing writes nothing"

	self writeAppDependencies: nil uses: #() projectNames: #().
	self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self deny: self lockFile exists.
	self assert: (self withTool: [ :tool | tool outdatedIn: self appDirectory ]) equals: #().
	self deny: self lockFile exists

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testOutdatedReportsBoth [
	"lib is pinned at 1.0.0: its requirement allows 1.2.0, and 2.0.0 is the newest. base is at its newest, so is not listed. Listing changes neither the lock file nor project.ston."

	| lockContents projectContents outdated |
	self appDependencyOnLibFrom100.
	self writeLock.
	lockContents := self lockFile contents.
	projectContents := self projectFile contents.
	outdated := self withTool: [ :tool | tool outdatedIn: self appDirectory ].
	self assert: outdated equals: {{'lib'. '1.0.0'. '1.2.0'. '2.0.0'}}.
	self assert: self lockFile contents equals: lockContents.
	self assert: self projectFile contents equals: projectContents

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testOutdatedWithoutLockIsAnError [
	"With no lock file there are no pins to compare: listing says to resolve first, and writes nothing"

	| projectContents description |
	self appDependencyOnLibFrom100.
	projectContents := self projectFile contents.
	description := self errorDescriptionOf: [ self withTool: [ :tool | tool outdatedIn: self appDirectory ] ].
	self assert: (description includesString: '''DepTestApp'' has no rowan/resolved.ston; run rowan resolve first').
	self deny: self lockFile exists.
	self assert: self projectFile contents equals: projectContents

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testResolveIsIdempotent [
	"A second resolve changes nothing, and leaves the same bytes; resolving again from no lock file writes the same bytes too"

	| first second contents |
	self appDependencyOnLibFrom100.
	first := self withTool: [ :tool | tool resolveIn: self appDirectory ].
	contents := self lockFile contents.
	second := self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self
		assert: first
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.2.0'}}.
	self assert: second equals: #().
	self assert: self lockFile contents equals: contents.
	self lockFile ensureDelete.
	self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self assert: self lockFile contents equals: contents

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testUpdateMovesWithinRange [
	"lib goes from 1.0.0 to 1.2.0, which its requirement allows, and not to 2.0.0"

	| changes |
	self appDependencyOnLibFrom100.
	self writeLock.
	changes := self withTool: [ :tool | tool update: nil in: self appDirectory ].
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'base') version equals: '1.0.0'.
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'lib') version equals: '1.2.0'.
	self assert: changes equals: {{'lib'. '1.0.0'. '1.2.0'}}

]

{ #category : 'tests' }
RwPrjDependenciesToolTest >> testUpdateOfAnUndeclaredIdentityIsAnError [
	"An identity that is neither declared nor locked is an error naming it, and the lock file is left as it was"

	| lockContents description |
	self appDependencyOnLibFrom100.
	self writeLock.
	lockContents := self lockFile contents.
	description := self errorDescriptionOf: [ self withTool: [ :tool | tool update: #('nosuchlib') in: self appDirectory ] ].
	self assert: (description includesString: 'nosuchlib').
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'private' }
RwPrjDependenciesToolTest >> withTool: aBlock [
	"Evaluate aBlock with Rowan projectTools dependencies, answering its dependency source from the sandbox"

	^ [ aBlock value: Rowan projectTools dependencies ]
		on: RwDependencySourceNotification
		do: [ :notification |
			sourceAsked := true.
			source projectRoot: notification projectRoot.
			notification resume: source ]

]

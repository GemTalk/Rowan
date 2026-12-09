"
Tests for a top-level project that has no packages of its own, only #dependencies, as an application that installs libraries ships: with the fixtures of RwDependencyLoadTest, DepTestApp declares lib and mcp_server #exact, and its Core component, which has no packages, uses lib's Core component and mcp_server's defaults. It has no rowan/src. Its load spec, rowan/specs/DepTestApp.ston, names Core and nothing else.
"
Class {
	#name : 'RwDependencyOnlyProjectTest',
	#superclass : 'RwDependencyLoadTest',
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'testing' }
RwDependencyOnlyProjectTest class >> shouldInheritSelectors [
	"The load tests run in RwDependencyLoadTest only"

	^ false

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> assertLoadedAtLibVersion: aString commit: aCommit [
	"lib's Core component is loaded at aString (aCommit), and not its Extra component; base and mcp_server are loaded at 1.0.0; each records that DepTestApp requires it. DepTestApp is loaded, with no packages."

	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: aString.
	self assert: (self classNamed: 'DepTestLibExtra') isNil.
	self assert: (Rowan image loadedProjectNamed: 'Lib') packageNames asArray equals: #('DepTestLib-Core').
	self assert: ((self classNamed: 'DepTestBase') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: ((self classNamed: 'DepTestMcp') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self loadedPinOf: 'Lib') commit equals: aCommit.
	self assert: (self loadedPinOf: 'Base') commit equals: baseCommit.
	self assert: (self loadedPinOf: 'Mcp') commit equals: self mcpCommit.
	#('Lib' 'Base' 'Mcp')
		do: [ :each | self assert: (Rowan image loadedProjectNamed: each) requiredBy asArray equals: #('DepTestApp') ].
	self assert: (Rowan image loadedProjectNamed: 'DepTestApp') packageNames isEmpty

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> loadedPinOf: projectName [

	^ RwDependencyPin fromSpec: (Rowan image loadedProjectNamed: projectName) dependencyPinSpec

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> mcpCommit [

	^ (self git: 'rev-parse ''1.0.0^{commit}''' in: sandbox / 'remotes' / 'mcp_server.git') trimBoth

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectInADirectoryNamedOtherwise [
	"The project's directory need not have the project's name: resolveIn: writes a lock file whose #requiredBy names the project, and loadIn: loads it under the project's name, from that lock file"

	| directory lockFile expected changes |
	directory := sandbox / 'projects' / 'deptestapp-install'.
	self writeAppLibVersion: '1.0.0' in: directory.
	lockFile := directory / 'rowan' / 'resolved.ston'.
	self withTool: [ :tool | tool resolveIn: directory ].
	expected := sandbox / 'expected-resolved.ston'.
	self writeLockTo: expected libVersion: '1.0.0' commit: libCommit100.
	self assert: lockFile contents equals: expected contents.
	self assert: ((RwResolvedDependencies readFrom: lockFile) pinFor: 'lib') requiredBy equals: #('DepTestApp').
	changes := self withTool: [ :tool | tool loadIn: directory ].
	self assertLoadedAtLibVersion: '1.0.0' commit: libCommit100.
	self assert: (Rowan image loadedProjectNamed: 'deptestapp-install' ifAbsent: [ nil ]) isNil.
	self assert: lockFile contents equals: expected contents.
	self
		assert: changes
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.0.0'}.
			{'mcp_server'. nil. '1.0.0'}}

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectLoadsFromLock [

	| lockContents |
	self writeAppLibVersion: '1.0.0'.
	self writeCommittedLockLibVersion: '1.0.0' commit: libCommit100.
	lockContents := self lockFile contents.
	self loadApp.
	self assertLoadedAtLibVersion: '1.0.0' commit: libCommit100.
	self assert: self lockFile contents equals: lockContents.
	self deny: (self appDirectory / 'rowan' / 'src') exists

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectLoadsFromLockThroughTheTool [

	| lockContents changes |
	self writeAppLibVersion: '1.0.0'.
	self writeCommittedLockLibVersion: '1.0.0' commit: libCommit100.
	lockContents := self lockFile contents.
	changes := self withTool: [ :tool | tool loadIn: self appDirectory ].
	self assertLoadedAtLibVersion: '1.0.0' commit: libCommit100.
	self assert: self lockFile contents equals: lockContents.
	self
		assert: changes
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.0.0'}.
			{'mcp_server'. nil. '1.0.0'}}

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectResolvesAndWritesLock [
	"The lock file written is the one testDependencyOnlyProjectLoadsFromLock loads from, byte for byte"

	| expected |
	self writeAppLibVersion: '1.0.0'.
	self deny: self lockFile exists.
	self loadApp.
	self assertLoadedAtLibVersion: '1.0.0' commit: libCommit100.
	expected := sandbox / 'expected-resolved.ston'.
	self writeLockTo: expected libVersion: '1.0.0' commit: libCommit100.
	self assert: self lockFile contents equals: expected contents

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectResolvesThroughTheToolThenLoads [

	| expected resolved loaded |
	self writeAppLibVersion: '1.0.0'.
	resolved := self withTool: [ :tool | tool resolveIn: self appDirectory ].
	self assert: (self classNamed: 'DepTestLibCore') isNil.
	expected := sandbox / 'expected-resolved.ston'.
	self writeLockTo: expected libVersion: '1.0.0' commit: libCommit100.
	self assert: self lockFile contents equals: expected contents.
	loaded := self withTool: [ :tool | tool loadIn: self appDirectory ].
	self assertLoadedAtLibVersion: '1.0.0' commit: libCommit100.
	self assert: self lockFile contents equals: expected contents.
	self assert: resolved equals: loaded.
	self
		assert: loaded
		equals:
			{{'base'. nil. '1.0.0'}.
			{'lib'. nil. '1.0.0'}.
			{'mcp_server'. nil. '1.0.0'}}

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectUpgradesItsOwnDependencies [
	"DepTestApp is the only project requiring lib: when its project.ston and lock file move lib to 1.1.0, lib is loaded at 1.1.0, and base and mcp_server stay as they were"

	| basePin mcpPin lockContents |
	self writeAppLibVersion: '1.0.0'.
	self writeLockTo: self lockFile libVersion: '1.0.0' commit: libCommit100.
	self loadApp.
	basePin := (Rowan image loadedProjectNamed: 'Base') dependencyPinSpec.
	mcpPin := (Rowan image loadedProjectNamed: 'Mcp') dependencyPinSpec.
	self writeAppLibVersion: '1.1.0'.
	self writeCommittedLockLibVersion: '1.1.0' commit: libCommit110.
	lockContents := self lockFile contents.
	self loadApp.
	self assertLoadedAtLibVersion: '1.1.0' commit: libCommit110.
	self assert: (Rowan image loadedProjectNamed: 'Base') dependencyPinSpec equals: basePin.
	self assert: (Rowan image loadedProjectNamed: 'Mcp') dependencyPinSpec equals: mcpPin.
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'tests' }
RwDependencyOnlyProjectTest >> testDependencyOnlyProjectUpgradesThroughTheTool [

	| lockContents changes |
	self writeAppLibVersion: '1.0.0'.
	self writeLockTo: self lockFile libVersion: '1.0.0' commit: libCommit100.
	self withTool: [ :tool | tool loadIn: self appDirectory ].
	self writeAppLibVersion: '1.1.0'.
	self writeCommittedLockLibVersion: '1.1.0' commit: libCommit110.
	lockContents := self lockFile contents.
	changes := self withTool: [ :tool | tool loadIn: self appDirectory ].
	self assertLoadedAtLibVersion: '1.1.0' commit: libCommit110.
	self assert: self lockFile contents equals: lockContents.
	self assert: changes equals: {{'lib'. '1.0.0'. '1.1.0'}}

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> withTool: aBlock [
	"Evaluate aBlock with Rowan projectTools dependencies, answering its dependency source from the sandbox"

	^ [ aBlock value: Rowan projectTools dependencies ]
		on: RwDependencySourceNotification
		do: [ :notification |
			source projectRoot: notification projectRoot.
			notification resume: source ]

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> writeAppLibVersion: aString [
	"Write DepTestApp in its directory (see writeAppLibVersion:in:)"

	self writeAppLibVersion: aString in: self appDirectory

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> writeAppLibVersion: aString in: aDirectory [
	"Write DepTestApp in aDirectory. It has no packages: its project.ston declares lib #exact aString and mcp_server #exact 1.0.0, its Core component uses lib/Core and mcp_server, and its default load spec loads Core"

	self
		write:
			'RwProjectSpecificationV2 {
	#specName : ''project'',
	#projectSpecPath : ''rowan'',
	#componentsPath : ''rowan/components'',
	#packagesPath : ''rowan/src'',
	#projectsPath : ''rowan/projects'',
	#specsPath : ''rowan/specs'',
	#packageFormat : ''tonel'',
	#packageConvention : ''RowanHybrid'',
	#dependencies : [
		{ #url : ''' , (self remote: 'lib') , ''', #exact : ''' , aString
				,
					''' },
		{ #url : ''' , (self remote: 'mcp_server')
				,
					''', #exact : ''1.0.0'' }
	]
}'
		to: aDirectory / 'rowan' / 'project.ston'.
	self
		writeComponent: 'Core'
		in: aDirectory
		dependencies: #('lib/Core' 'mcp_server')
		projectNames: #()
		packageNames: #().
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''DepTestApp'',
	#projectName : ''DepTestApp'',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'' ]
}'
		to: aDirectory / 'rowan' / 'specs' / 'DepTestApp.ston'

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> writeCommittedLockLibVersion: aString commit: aCommit [
	"Write DepTestApp's lock file (see writeLockTo:libVersion:commit:) as committed after an edit by hand: with a trailing line feed, which Rowan does not write, so that a load that rewrote it would be seen"

	self writeLockTo: self lockFile libVersion: aString commit: aCommit.
	self write: self lockFile contents , (String with: Character lf) to: self lockFile

]

{ #category : 'private' }
RwDependencyOnlyProjectTest >> writeLockTo: aFileReference libVersion: aString commit: aCommit [
	"Write the lock file of DepTestApp, which pins lib, which DepTestApp requires, to aString at aCommit; base, which lib needs, to 1.0.0; and mcp_server, which DepTestApp requires, to 1.0.0"

	RwResolvedDependencies new
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'lib';
								at: #url put: (self remote: 'lib');
								at: #version put: aString;
								at: #commit put: aCommit;
								at: #requiredBy put: #('DepTestApp');
								yourself));
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'base';
								at: #url put: (self remote: 'base');
								at: #version put: '1.0.0';
								at: #commit put: baseCommit;
								at: #requiredBy put: #('lib');
								yourself));
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'mcp_server';
								at: #url put: (self remote: 'mcp_server');
								at: #version put: '1.0.0';
								at: #commit put: self mcpCommit;
								at: #requiredBy put: #('DepTestApp');
								yourself));
		writeTo: aFileReference

]

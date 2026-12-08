"
Tests for loading a project's #dependencies as its lock file (rowan/resolved.ston) pins them, against bare git repositories built in the test sandbox: base (project Base) tagged 1.0.0; lib (project Lib, components Core and Extra; Core uses base, which lib declares #exact 1.0.0) tagged 1.0.0 and 1.1.0; and mcp_server, which holds the project Mcp. The top-level project DepTestApp is written to the sandbox by each test, with the dependencies it declares and uses. Dependencies are fetched into a cache in the sandbox, through a handler for RwDependencySourceNotification. No network is used; loaded projects and the sandbox are removed in tearDown.
"
Class {
	#name : 'RwDependencyLoadTest',
	#superclass : 'RwAbstractTest',
	#instVars : [
		'sandbox',
		'source',
		'sourceAsked',
		'baseCommit',
		'libCommit100',
		'libCommit110'
	],
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'private' }
RwDependencyLoadTest >> appDirectory [

	^ sandbox / 'projects' / 'DepTestApp'

]

{ #category : 'private' }
RwDependencyLoadTest >> appLoadSpec [

	| loadSpec |
	loadSpec := RwLoadSpecificationV2 new
		projectName: 'DepTestApp';
		projectsHome: sandbox / 'projects';
		diskUrl: 'file:' , self appDirectory pathString;
		componentNames: #('Core');
		yourself.
	loadSpec gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName.
	^ loadSpec

]

{ #category : 'private' }
RwDependencyLoadTest >> classNamed: aString [

	^ Rowan platform globalNamed: aString

]

{ #category : 'private' }
RwDependencyLoadTest >> commitAndTag: aTag in: aDirectory [
	"Commit everything in aDirectory, tag it aTag and answer the commit"

	self git: 'add -A; git commit -q -m ' , aTag , '; git tag ' , aTag in: aDirectory.
	^ (self git: 'rev-parse HEAD' in: aDirectory) trimBoth

]

{ #category : 'private' }
RwDependencyLoadTest >> errorDescriptionOf: aBlock [
	"Answer the description of the Error aBlock signals; fail if it signals none"

	aBlock on: Error do: [ :ex | ^ ex description ].
	self assert: false description: 'Expected an Error'

]

{ #category : 'private' }
RwDependencyLoadTest >> git: argsString in: aDirectory [

	^ Rowan gitTools performOnServer: 'set -e; cd ''' , aDirectory pathString , '''; git ' , argsString

]

{ #category : 'private' }
RwDependencyLoadTest >> loadApp [
	"Load DepTestApp with RwResolvedProjectV2>>load"

	^ self loadAppBy: [ :loadSpec | loadSpec resolveProject load ]

]

{ #category : 'private' }
RwDependencyLoadTest >> loadAppBy: aBlock [
	"Load DepTestApp by evaluating aBlock with its load spec, answering its dependency source from the sandbox"

	^ [ aBlock value: self appLoadSpec ]
		on: RwDependencySourceNotification
		do: [ :notification | 
			sourceAsked := true.
			source projectRoot: notification projectRoot.
			notification resume: source ]

]

{ #category : 'private' }
RwDependencyLoadTest >> lockFile [

	^ self appDirectory / 'rowan' / 'resolved.ston'

]

{ #category : 'private' }
RwDependencyLoadTest >> newWorkNamed: aString [
	"A new git working directory for the fixture repository aString"

	| work |
	work := sandbox / 'work' / aString.
	work ensureCreateDirectory.
	self git: 'init -q' in: work.
	self
		git:
			'config user.name RowanTest; git config user.email rowan@example.com; git config commit.gpgsign false; git config tag.gpgsign false'
		in: work.
	^ work

]

{ #category : 'private' }
RwDependencyLoadTest >> projectNames [

	^ #('DepTestApp' 'Lib' 'Base' 'Mcp')

]

{ #category : 'private' }
RwDependencyLoadTest >> publish: aString [
	"Make the bare repository remotes/<aString>.git from the working directory work/<aString>"

	(sandbox / 'remotes') ensureCreateDirectory.
	self git: 'clone -q --bare ' , (sandbox / 'work' / aString) pathString , ' ' , aString , '.git' in: sandbox / 'remotes'

]

{ #category : 'private' }
RwDependencyLoadTest >> remote: aString [

	^ (sandbox / 'remotes' / (aString , '.git')) pathString

]

{ #category : 'running' }
RwDependencyLoadTest >> setUp [

	| work |
	super setUp.
	self unloadProjects.
	sourceAsked := false.
	sandbox := self _testRowanProjectsSandbox / 'RwDependencyLoadTest'.
	sandbox ensureDeleteAll.
	work := self newWorkNamed: 'base'.
	self writeProject: 'Base' in: work dependencies: '' componentNames: #('Core').
	self writeComponent: 'Core' in: work dependencies: #() projectNames: #() packageNames: #('DepTestBase-Core').
	self writePackage: 'DepTestBase-Core' className: 'DepTestBase' version: '1.0.0' in: work.
	baseCommit := self commitAndTag: '1.0.0' in: work.
	self publish: 'base'.
	work := self newWorkNamed: 'lib'.
	self
		writeProject: 'Lib'
		in: work
		dependencies: '{ #url : ''' , (self remote: 'base') , ''', #exact : ''1.0.0'' }'
		componentNames: #('Core' 'Extra').
	self writeComponent: 'Core' in: work dependencies: #('base') projectNames: #() packageNames: #('DepTestLib-Core').
	self writeComponent: 'Extra' in: work dependencies: #() projectNames: #() packageNames: #('DepTestLib-Extra').
	self writePackage: 'DepTestLib-Core' className: 'DepTestLibCore' version: '1.0.0' in: work.
	self writePackage: 'DepTestLib-Extra' className: 'DepTestLibExtra' version: '1.0.0' in: work.
	libCommit100 := self commitAndTag: '1.0.0' in: work.
	self writePackage: 'DepTestLib-Core' className: 'DepTestLibCore' version: '1.1.0' in: work.
	libCommit110 := self commitAndTag: '1.1.0' in: work.
	self publish: 'lib'.
	work := self newWorkNamed: 'mcp_server'.
	self writeProject: 'Mcp' in: work dependencies: '' componentNames: #('Core').
	self writeComponent: 'Core' in: work dependencies: #() projectNames: #() packageNames: #('DepTestMcp-Core').
	self writePackage: 'DepTestMcp-Core' className: 'DepTestMcp' version: '1.0.0' in: work.
	self commitAndTag: '1.0.0' in: work.
	self publish: 'mcp_server'.
	source := RwGitDependencySource new
		cacheRoot: sandbox / 'cache';
		yourself

]

{ #category : 'private' }
RwDependencyLoadTest >> symbolDictionaryHolding: aClassName [
	"The name of the symbol dictionary that holds the class named aClassName, or nil"

	^ (Rowan image symbolList detect: [ :each | (each at: aClassName asSymbol ifAbsent: [ nil ]) notNil ] ifNone: [ nil ])
		ifNotNil: [ :dictionary | dictionary name ]

]

{ #category : 'private' }
RwDependencyLoadTest >> symbolDictionaryNameFor: projectName [
	"Each fixture project's own load spec places it in its own test symbol dictionary"

	projectName = 'DepTestApp'
		ifTrue: [ ^ self _symbolDictionaryName ].
	projectName = 'Lib'
		ifTrue: [ ^ self _symbolDictionaryName1 ].
	^ self _symbolDictionaryName2

]

{ #category : 'running' }
RwDependencyLoadTest >> tearDown [

	self unloadProjects.
	sandbox ifNotNil: [ sandbox ensureDeleteAll ].
	super tearDown

]

{ #category : 'tests' }
RwDependencyLoadTest >> testComponentReferenceLoadsOneComponent [

	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib/Core')
		projectNames: #().
	self loadApp.
	self assert: (self classNamed: 'DepTestLibCore') notNil.
	self assert: (self classNamed: 'DepTestBase') notNil.
	self assert: (self classNamed: 'DepTestLibExtra') isNil.
	self
		assert: (Rowan image loadedProjectNamed: 'Lib') packageNames asArray sort
		equals: #('DepTestLib-Core')

]

{ #category : 'tests' }
RwDependencyLoadTest >> testDependenciesOnlyInTheTopLevelProject [
	"Lib declares and uses #dependencies, but DepTestApp reaches it only through #projectNames: the load is refused, naming Lib, and writes no lock file"

	| description |
	self writeAppDependencies: nil uses: #() projectNames: #('Lib').
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Lib'',
	#projectName : ''Lib'',
	#gitUrl : ''file:' , (sandbox / 'work' / 'lib') pathString
				,
					''',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'' ]
}'
		to: self appDirectory / 'rowan' / 'projects' / 'Lib.ston'.
	description := self errorDescriptionOf: [ self loadApp ].
	self assert: (description includesString: 'Lib').
	self assert: (description includesString: 'top-level project').
	self assert: (self classNamed: 'DepTestApp') isNil.
	self deny: self lockFile exists.
	self deny: (sandbox / 'work' / 'lib' / 'rowan' / 'resolved.ston') exists

]

{ #category : 'tests' }
RwDependencyLoadTest >> testDependencyKeepsItsOwnPlacement [
	"The top-level project's platform properties place the top-level project only: each dependency loads where its own load spec puts it"

	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self loadApp.
	self assert: (self symbolDictionaryHolding: 'DepTestApp') equals: self _symbolDictionaryName.
	self assert: (self symbolDictionaryHolding: 'DepTestLibCore') equals: self _symbolDictionaryName1.
	self assert: (self symbolDictionaryHolding: 'DepTestBase') equals: self _symbolDictionaryName2

]

{ #category : 'tests' }
RwDependencyLoadTest >> testLoadProjectSetLoadsDependencies [
	"RwResolvedProjectV2>>loadProjectSet reads the project set another way than #load"

	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self loadAppBy: [ :loadSpec | loadSpec resolveProject loadProjectSet ].
	self assert: self lockFile exists.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self classNamed: 'DepTestBase') notNil

]

{ #category : 'tests' }
RwDependencyLoadTest >> testLoadResolvesAgainALockWithoutRequiredBy [
	"A lock file written before #requiredBy, which marked transitive pins with #transitive, is out of date: the load resolves again and rewrites it"

	| lock |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self
		write:
			'RwResolvedDependencies {
	#pins : [
		{ #identity : ''base'', #url : ''' , (self remote: 'base') , ''', #version : ''1.0.0'', #commit : ''' , baseCommit
				, ''', #transitive : true },
		{ #identity : ''lib'', #url : ''' , (self remote: 'lib') , ''', #version : ''1.0.0'', #commit : ''' , libCommit100
				,
					''' }
	]
}'
		to: self lockFile.
	self loadApp.
	self deny: (self lockFile contents includesString: 'transitive').
	lock := RwResolvedDependencies readFrom: self lockFile.
	self assert: (lock pinFor: 'lib') requiredBy equals: #('DepTestApp').
	self assert: (lock pinFor: 'base') requiredBy equals: #('lib').
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self classNamed: 'DepTestBase') notNil

]

{ #category : 'tests' }
RwDependencyLoadTest >> testLoadResolvesAndWritesLock [

	| lock |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self deny: self lockFile exists.
	self loadApp.
	self assert: self lockFile exists.
	lock := RwResolvedDependencies readFrom: self lockFile.
	self assert: (lock pins collect: [ :each | each identity ]) asArray equals: #('base' 'lib').
	self assert: (lock pinFor: 'lib') commit equals: libCommit100.
	self assert: (lock pinFor: 'base') commit equals: baseCommit.
	self assert: (lock pinFor: 'lib') requiredBy equals: #('DepTestApp').
	self assert: (lock pinFor: 'base') requiredBy equals: #('lib').
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self classNamed: 'DepTestLibExtra') notNil.
	self assert: ((self classNamed: 'DepTestBase') ifNotNil: [ :class | class version ]) equals: '1.0.0'

]

{ #category : 'tests' }
RwDependencyLoadTest >> testLoadUsesExistingLock [
	"lib is required #from 1.0.0, a range, which this resolver refuses: the load must use the lock, which pins 1.0.0 although 1.1.0 exists"

	| lockContents |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self writeLock.
	lockContents := self lockFile contents.
	self loadApp.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self classNamed: 'DepTestBase') notNil.
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'tests' }
RwDependencyLoadTest >> testMovedTagIsRefused [

	| description |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self writeLock.
	self git: 'tag -f 1.0.0 ' , libCommit110 in: sandbox / 'remotes' / 'lib.git'.
	description := self errorDescriptionOf: [ self loadApp ].
	self assert: (description includesString: 'lib').
	self assert: (description includesString: '1.0.0').
	self assert: (description includesString: libCommit100).
	self assert: (description includesString: libCommit110).
	self assert: (self classNamed: 'DepTestLibCore') isNil

]

{ #category : 'tests' }
RwDependencyLoadTest >> testNilSourceFallsBackToTheDefault [
	"A source notification answered with nil (by an outer handler, say) gives the default source, not nil. The lock file is satisfied, so nothing is fetched."

	| project load |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	self writeLock.
	project := self appLoadSpec resolveProject.
	load := [ RwDependencyLoad forProject: project ]
		on: RwDependencySourceNotification
		do: [ :notification | notification resume: nil ].
	self assert: (load source isKindOf: RwGitDependencySource).
	self assert: load source projectRoot pathString equals: self appDirectory pathString

]

{ #category : 'tests' }
RwDependencyLoadTest >> testOldAndNewSameIdentityIsAnError [
	"DepTestApp reaches Lib both through #projectNames (rowan/projects/Lib.ston) and as the dependency lib. The refused load leaves no lock file."

	| description |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #('Lib').
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Lib'',
	#projectName : ''Lib'',
	#gitUrl : ''file:' , (sandbox / 'work' / 'lib') pathString
				,
					''',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'' ]
}'
		to: self appDirectory / 'rowan' / 'projects' / 'Lib.ston'.
	description := self errorDescriptionOf: [ self loadApp ].
	self assert: (description includesString: 'Lib').
	self assert: (description includesString: 'projectNames').
	self assert: (description includesString: 'dependencies').
	self assert: (self classNamed: 'DepTestApp') isNil.
	self assert: (self classNamed: 'DepTestLibCore') isNil.
	self deny: self lockFile exists

]

{ #category : 'tests' }
RwDependencyLoadTest >> testOldAndNewSameIdentityIsAnErrorInProjectSet [
	"As testOldAndNewSameIdentityIsAnError, through RwResolvedProjectV2>>loadProjectSet"

	| description |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #('Lib').
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Lib'',
	#projectName : ''Lib'',
	#gitUrl : ''file:' , (sandbox / 'work' / 'lib') pathString
				,
					''',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'' ]
}'
		to: self appDirectory / 'rowan' / 'projects' / 'Lib.ston'.
	description := self errorDescriptionOf: [ self loadAppBy: [ :loadSpec | loadSpec resolveProject loadProjectSet ] ].
	self assert: (description includesString: 'Lib').
	self assert: (description includesString: 'projectNames').
	self assert: (description includesString: 'dependencies').
	self assert: (self classNamed: 'DepTestApp') isNil.
	self assert: (self classNamed: 'DepTestLibCore') isNil.
	self deny: self lockFile exists

]

{ #category : 'tests' }
RwDependencyLoadTest >> testOnlyActiveComponentsLoadTheirDependencies [
	"DepTestApp's Special subcomponent, under a condition the load does not have, uses mcp_server: mcp_server is loaded only once the load has that condition"

	| core special |
	self
		writeAppDependencies:
			'{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }, { #url : ''' , (self remote: 'mcp_server')
				, ''', #exact : ''1.0.0'' }'
		uses: #('lib')
		projectNames: #().
	core := RwLoadComponent newNamed: 'Core'.
	core
		dependencies: #('lib');
		addPackageNames: #('DepTestApp-Core');
		addComponentNamed: 'Special'.
	self write: (STON toStringPretty: core) to: self appDirectory / 'rowan' / 'components' / 'Core.ston'.
	special := RwSubcomponent newNamed: 'Special'.
	special
		condition: 'neverMatchingCondition';
		dependencies: #('mcp_server').
	self write: (STON toStringPretty: special) to: self appDirectory / 'rowan' / 'components' / 'Special.ston'.
	self loadApp.
	self assert: (self classNamed: 'DepTestLibCore') notNil.
	self assert: (self classNamed: 'DepTestMcp') isNil.
	self
		loadAppBy: [ :loadSpec |
			loadSpec customConditionalAttributes: #('neverMatchingCondition').
			loadSpec resolveProject load ].
	self assert: (self classNamed: 'DepTestMcp') notNil

]

{ #category : 'tests' }
RwDependencyLoadTest >> testProjectNameDiffersFromIdentity [
	"mcp_server holds the project Mcp: it loads as Mcp, and the lock file records the identity mcp_server"

	| lock |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'mcp_server') , ''', #exact : ''1.0.0'' }'
		uses: #('mcp_server')
		projectNames: #().
	self loadApp.
	self assert: (Rowan image loadedProjectNamed: 'Mcp' ifAbsent: [ nil ]) notNil.
	self assert: (Rowan image loadedProjectNamed: 'mcp_server' ifAbsent: [ nil ]) isNil.
	self assert: (self classNamed: 'DepTestMcp') notNil.
	lock := RwResolvedDependencies readFrom: self lockFile.
	self assert: (lock pins collect: [ :each | each identity ]) asArray equals: #('mcp_server')

]

{ #category : 'tests' }
RwDependencyLoadTest >> testProjectNamesReachesProjectDeclaringUnusedDependencies [
	"Lib declares #dependencies, but DepTestApp reaches it through #projectNames and loads only its Extra component, which uses none: it loads as before, with no lock file and no dependency source"

	self writeAppDependencies: nil uses: #() projectNames: #('Lib').
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Lib'',
	#projectName : ''Lib'',
	#gitUrl : ''file:' , (sandbox / 'work' / 'lib') pathString
				,
					''',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Extra'' ]
}'
		to: self appDirectory / 'rowan' / 'projects' / 'Lib.ston'.
	self loadApp.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: (self classNamed: 'DepTestLibExtra') notNil.
	self assert: (self classNamed: 'DepTestLibCore') isNil.
	self assert: (self classNamed: 'DepTestBase') isNil.
	self deny: self lockFile exists.
	self deny: (sandbox / 'work' / 'lib' / 'rowan' / 'resolved.ston') exists.
	self deny: sourceAsked.
	self deny: (sandbox / 'cache') exists

]

{ #category : 'tests' }
RwDependencyLoadTest >> testProjectWithoutDependenciesLoadsAsBefore [
	"No lock file is written and no dependency source is asked for"

	self writeAppDependencies: nil uses: #() projectNames: #().
	self loadApp.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self deny: self lockFile exists.
	self deny: sourceAsked.
	self deny: (sandbox / 'cache') exists

]

{ #category : 'tests' }
RwDependencyLoadTest >> testResolvedLoadSpecSetLoadsDependencies [
	"RwLoadSpecificationV2>>resolve answers a load spec set, which then loads"

	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib/Core')
		projectNames: #().
	self loadAppBy: [ :loadSpec | loadSpec resolve load ].
	self assert: self lockFile exists.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: (self classNamed: 'DepTestLibExtra') isNil.
	self assert: (self classNamed: 'DepTestBase') notNil

]

{ #category : 'tests' }
RwDependencyLoadTest >> testUndeclaredDependencyIsAnError [
	"A component that uses an identity its project does not declare is an error naming the component and that identity; identities compare without regard to case"

	| description |
	self
		writeAppDependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('LIB' 'Missing/Core')
		projectNames: #().
	description := self errorDescriptionOf: [ self loadApp ].
	self assert: (description includesString: '''Core''').
	self assert: (description includesString: 'Missing').
	self deny: (description includesString: 'LIB').
	self assert: (self classNamed: 'DepTestApp') isNil

]

{ #category : 'private' }
RwDependencyLoadTest >> unloadProjects [

	self projectNames
		do: [ :projectName | 
			(Rowan image loadedProjectNamed: projectName ifAbsent: [ nil ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]

]

{ #category : 'private' }
RwDependencyLoadTest >> write: aString to: aFileReference [

	aFileReference parent ensureCreateDirectory.
	aFileReference
		writeStreamDo: [ :stream | 
			stream
				truncate;
				nextPutAll: aString ]

]

{ #category : 'private' }
RwDependencyLoadTest >> writeAppDependencies: dependenciesStringOrNil uses: references projectNames: projectNames [
	"Write DepTestApp, declaring dependenciesStringOrNil (none when nil) and with a Core component that uses references and has projectNames"

	self
		writeProject: 'DepTestApp'
		in: self appDirectory
		dependencies: dependenciesStringOrNil
		componentNames: #('Core').
	self
		writeComponent: 'Core'
		in: self appDirectory
		dependencies: references
		projectNames: projectNames
		packageNames: #('DepTestApp-Core').
	self writePackage: 'DepTestApp-Core' className: 'DepTestApp' version: '1.0.0' in: self appDirectory

]

{ #category : 'private' }
RwDependencyLoadTest >> writeComponent: componentName in: aDirectory dependencies: references projectNames: projectNames packageNames: packageNames [

	| component |
	component := RwLoadComponent newNamed: componentName.
	component
		dependencies: references;
		addPackageNames: packageNames.
	projectNames do: [ :each | component addProjectNamed: each ].
	self write: (STON toStringPretty: component) to: aDirectory / 'rowan' / 'components' / (componentName , '.ston')

]

{ #category : 'private' }
RwDependencyLoadTest >> writeLock [
	"Pin lib to 1.0.0 and base, which lib needs, to 1.0.0"

	self writeLockTo: self lockFile projectName: 'DepTestApp'

]

{ #category : 'private' }
RwDependencyLoadTest >> writeLockTo: aFileReference projectName: aProjectName [
	"Write the lock file of the project named aProjectName, which pins lib, which that project requires, to 1.0.0, and base, which lib needs, to 1.0.0"

	RwResolvedDependencies new
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'lib';
								at: #url put: (self remote: 'lib');
								at: #version put: '1.0.0';
								at: #commit put: libCommit100;
								at: #requiredBy put: {aProjectName};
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
		writeTo: aFileReference

]

{ #category : 'private' }
RwDependencyLoadTest >> writePackage: packageName className: className version: versionString in: aDirectory [
	"A package holding one class, whose class answers versionString to #version"

	| packageDirectory |
	packageDirectory := aDirectory / 'rowan' / 'src' / packageName.
	self write: 'Package { #name : ''' , packageName , ''' }' to: packageDirectory / 'package.st'.
	self
		write:
			'Class {
	#name : ''' , className , ''',
	#superclass : ''Object'',
	#category : ''' , packageName
				,
					'''
}

{ #category : ''accessing'' }
' , className , ' class >> version [
	^ ''' , versionString
				,
					'''
]
'
		to: packageDirectory / (className , '.class.st')

]

{ #category : 'private' }
RwDependencyLoadTest >> writeProject: projectName in: aDirectory dependencies: dependenciesStringOrNil componentNames: componentNames [
	"Write rowan/project.ston, declaring dependenciesStringOrNil (none when nil), and the default load spec rowan/specs/<projectName>.ston, which loads componentNames"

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
	#packageConvention : ''RowanHybrid'''
				,
					((dependenciesStringOrNil isNil or: [ dependenciesStringOrNil isEmpty ])
						ifTrue: [ '' ]
						ifFalse: [ ',
	#dependencies : [ ' , dependenciesStringOrNil , ' ]' ]) , '
}'
		to: aDirectory / 'rowan' / 'project.ston'.
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''' , projectName , ''',
	#projectName : ''' , projectName
				,
					''',
	#gitUrl : ''https://example.com/acme/' , projectName
				,
					'.git'',
	#revision : ''main'',
	#projectSpecFile : ''rowan/project.ston'',
	#platformProperties : { ''gemstone'' : { ''allusers'' : { #defaultSymbolDictName : ''' , (self symbolDictionaryNameFor: projectName) , ''' } } },
	#componentNames : ['
				, (componentNames inject: '' into: [ :acc :each | acc , (acc isEmpty ifTrue: [ ' ''' ] ifFalse: [ ', ''' ]) , each , '''' ])
				,
					' ]
}'
		to: aDirectory / 'rowan' / 'specs' / (projectName , '.ston')

]

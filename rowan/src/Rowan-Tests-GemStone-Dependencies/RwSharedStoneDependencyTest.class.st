"
Tests for several top-level projects (applications) sharing one stone, with the fixtures of RwDependencyLoadTest: a second application, DepTestApp2, is written beside DepTestApp. A stone holds one version of each dependency: one already loaded at a version that satisfies a new load is used as it is, and a load that needs another version of a dependency some other loaded application uses is refused before the image changes. A project the GemStone product ships (Rowan, here) is checked against its loaded version, never fetched or replaced. A dependency an application no longer declares stays loaded, and is reported as no longer required by it.
"
Class {
	#name : 'RwSharedStoneDependencyTest',
	#superclass : 'RwDependencyLoadTest',
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'testing' }
RwSharedStoneDependencyTest class >> shouldInheritSelectors [
	"The load tests run in RwDependencyLoadTest only"

	^ false

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> appDirectoryNamed: appName [

	^ sandbox / 'projects' / appName

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> handLoad: projectName from: aString [
	"Load the fixture project projectName from its working directory work/<aString>, by hand: not as a dependency"

	| loadSpec |
	loadSpec := RwLoadSpecificationV2 new
		projectName: projectName;
		projectAlias: aString;
		projectsHome: sandbox / 'work';
		diskUrl: 'file:' , (sandbox / 'work' / aString) pathString;
		componentNames: #('Core');
		yourself.
	loadSpec gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName2.
	^ loadSpec resolveProject load

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> handLoad: projectName from: aString version: versionString [
	"Load the fixture project projectName by hand, as handLoad:from: does, from a project.ston that gives it the version versionString"

	self
		write:
			'RwProjectSpecificationV4 {
	#specName : ''project'',
	#projectVersion : ''' , versionString
				,
					''',
	#projectSpecPath : ''rowan'',
	#componentsPath : ''rowan/components'',
	#packagesPath : ''rowan/src'',
	#projectsPath : ''rowan/projects'',
	#specsPath : ''rowan/specs'',
	#packageFormat : ''tonel'',
	#packageConvention : ''RowanHybrid''
}'
		to: sandbox / 'work' / aString / 'rowan' / 'project.ston'.
	^ self handLoad: projectName from: aString

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> load: appName [
	"Load the application appName with RwResolvedProjectV2>>load, answering its dependency source from the sandbox"

	^ self withSourceDo: [ (self loadSpecNamed: appName) resolveProject load ]

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> loadSpecNamed: appName [

	| loadSpec |
	loadSpec := RwLoadSpecificationV2 new
		projectName: appName;
		projectsHome: sandbox / 'projects';
		diskUrl: 'file:' , (self appDirectoryNamed: appName) pathString;
		componentNames: #('Core');
		yourself.
	loadSpec gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName.
	^ loadSpec

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> projectNames [
	"Unloaded in this order: the applications before their dependencies"

	^ #('DepTestApp' 'DepTestApp2' 'Lib' 'Base' 'Mcp')

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> reports: aString during: aBlock [
	"Answer the texts of the notifications whose text includes aString, signalled while evaluating aBlock"

	| reports |
	reports := OrderedCollection new.
	aBlock
		on: Notification
		do: [ :notification |
			((notification messageText ifNil: [ '' ]) includesString: aString)
				ifTrue: [
					reports add: notification messageText.
					notification resume: nil ]
				ifFalse: [ notification pass ] ].
	^ reports

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> reportsDuring: aBlock [
	"Answer the descriptions of the dependencies reported, while evaluating aBlock, as no longer required"

	^ self reports: 'no longer required' during: aBlock

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> requiredByOf: projectName [

	^ (Rowan image loadedProjectNamed: projectName) requiredBy

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> rowanRequirement: aString [
	"A dependency on Rowan, whose url names a repository that does not exist: Rowan must never be fetched"

	^ '{ #url : ''' , (sandbox / 'remotes' / 'Rowan.git') pathString , ''', #from : ''' , aString , ''' }'

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> symbolDictionaryNameFor: projectName [

	projectName = 'DepTestApp2'
		ifTrue: [ ^ self _symbolDictionaryName ].
	^ super symbolDictionaryNameFor: projectName

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testAppUpdatesItsOwnLibrary [
	"No other application requires lib, so when DepTestApp's lock file moves lib to 1.1.0, lib 1.1.0 is loaded"

	| lockFile |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib').
	lockFile := (self appDirectoryNamed: 'DepTestApp') / 'rowan' / 'resolved.ston'.
	self writeLockTo: lockFile projectName: 'DepTestApp' libVersion: '1.0.0' commit: libCommit100.
	self load: 'DepTestApp'.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self writeLockTo: lockFile projectName: 'DepTestApp' libVersion: '1.1.0' commit: libCommit110.
	self load: 'DepTestApp'.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.1.0'.
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp')

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testDependencyCanBeDiffed [
	"Lib was loaded as a dependency of DepTestApp: comparing it with its checkout only reads it, so it is allowed. It finds no change, writes nothing into the checkout, and records nothing. Loading Lib as a top-level project is still refused (testDependencyIsNotReloadedAsTopLevelProject)."

	| checkout pinSpec patches |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib').
	self writeLockTo: (self appDirectoryNamed: 'DepTestApp') / 'rowan' / 'resolved.ston' projectName: 'DepTestApp' libVersion: '1.0.0' commit: libCommit100.
	self load: 'DepTestApp'.
	checkout := (Rowan projectNamed: 'Lib') repositoryRoot asFileReference.
	pinSpec := (Rowan image loadedProjectNamed: 'Lib') dependencyPinSpec.
	patches := self withSourceDo: [ Rowan projectTools diff patchesForProjectNamed: 'Lib' ].
	self deny: patches isEmpty.
	patches do: [ :each | self assert: each value operations isEmpty description: each key ].
	self assert: (self git: 'status --porcelain' in: checkout) trimSeparators equals: ''.
	self deny: (checkout / 'rowan' / 'resolved.ston') exists.
	self assert: (Rowan image loadedProjectNamed: 'Lib') dependencyPinSpec equals: pinSpec.
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp').
	self assert: (self requiredByOf: 'Base') asArray equals: #('DepTestApp')

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testDependencyIsNotReloadedAsTopLevelProject [
	"Lib and Base were loaded as dependencies of DepTestApp: loading either as a top-level project is refused, naming DepTestApp, and changes nothing. Lib's own lock file is neither used nor written into its checkout."

	| checkout pinSpec description |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib').
	self writeLockTo: (self appDirectoryNamed: 'DepTestApp') / 'rowan' / 'resolved.ston' projectName: 'DepTestApp' libVersion: '1.0.0' commit: libCommit100.
	self load: 'DepTestApp'.
	checkout := (Rowan projectNamed: 'Lib') repositoryRoot asFileReference.
	pinSpec := (Rowan image loadedProjectNamed: 'Lib') dependencyPinSpec.
	description := self errorDescriptionOf: [ self withSourceDo: [ Rowan projectTools load loadProjectNamed: 'Lib' ] ].
	#('''Lib''' 'dependency' '''DepTestApp''')
		do: [ :each | self assert: (description includesString: each) description: each , ' in ' , description ].
	self deny: (checkout / 'rowan' / 'resolved.ston') exists.
	description := self
		errorDescriptionOf: [ self withSourceDo: [ (Rowan projectNamed: 'Base') loadSpecification resolveProject load ] ].
	#('''Base''' 'dependency' '''DepTestApp''')
		do: [ :each | self assert: (description includesString: each) description: each , ' in ' , description ].
	description := self errorDescriptionOf: [ self withSourceDo: [ (Rowan projectNamed: 'Lib') loadProjectSet ] ].
	#('''Lib''' 'dependency' '''DepTestApp''')
		do: [ :each | self assert: (description includesString: each) description: each , ' in ' , description ].
	description := self
		errorDescriptionOf: [ self withSourceDo: [ (Rowan projectNamed: 'Lib') loadSpecification resolveProject loadProjectSet ] ].
	#('''Lib''' 'dependency' '''DepTestApp''')
		do: [ :each | self assert: (description includesString: each) description: each , ' in ' , description ].
	self deny: (checkout / 'rowan' / 'resolved.ston') exists.
	self assert: (Rowan image loadedProjectNamed: 'Lib') dependencyPinSpec equals: pinSpec.
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp').
	self assert: (self requiredByOf: 'Base') asArray equals: #('DepTestApp')

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testDependencyReachedThroughProjectNamesLoadsAsBefore [
	"Base was loaded as a dependency of DepTestApp. DepTestApp2 declares no #dependencies, and reaches Base and Mcp the old way, through #projectNames: it loads as it did before dependencies, whether by RwResolvedProjectV2>>load (Mcp is absent, so the whole project set is read and loaded), by loadProjectNamed: or by loadProjectSet. Only the project a load is asked for is refused when it was loaded as a dependency."

	| directory |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'base') , ''', #from : ''1.0.0'' }'
		uses: #('base').
	self load: 'DepTestApp'.
	self assert: (Rowan image loadedProjectNamed: 'Base') dependencyPinSpec notNil.
	directory := self appDirectoryNamed: 'DepTestApp2'.
	self
		writeProject: 'DepTestApp2'
		in: directory
		dependencies: nil
		componentNames: #('Core').
	self
		writeComponent: 'Core'
		in: directory
		dependencies: #()
		projectNames: #('Base' 'Mcp')
		packageNames: #('DepTestApp2-Core').
	self writePackage: 'DepTestApp2-Core' className: 'DepTestApp2' version: '1.0.0' in: directory.
	#('Base' 'Mcp')
		with: #('base' 'mcp_server')
		do: [ :projectName :workName |
			self
				write:
					'RwLoadSpecificationV2 {
	#specName : ''' , projectName , ''',
	#projectName : ''' , projectName , ''',
	#diskUrl : ''file:' , (sandbox / 'work' / workName) pathString
						,
							''',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'' ]
}'
				to: directory / 'rowan' / 'projects' / (projectName , '.ston') ].
	self load: 'DepTestApp2'.
	self assert: (self classNamed: 'DepTestApp2') notNil.
	self assert: (self classNamed: 'DepTestMcp') notNil.
	self assert: (self classNamed: 'DepTestBase') notNil.
	self withSourceDo: [ Rowan projectTools load loadProjectNamed: 'DepTestApp2' ].
	self withSourceDo: [ (Rowan projectNamed: 'DepTestApp2') loadProjectSet ].
	self assert: (self classNamed: 'DepTestApp2') notNil.
	self assert: (self classNamed: 'DepTestBase') notNil

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testHandLoadedDependencyKeepsItsPin [
	"Base was loaded by hand at a version DepTestApp allows: the load uses it as it is, writes nothing into it, and leaves the lock file, which pins base, as it was. Resolving in this stone leaves the lock file as it was too."

	| directory lockFile contents |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'base') , ''', #from : ''1.0.0'' }'
		uses: #('base').
	directory := self appDirectoryNamed: 'DepTestApp'.
	lockFile := directory / 'rowan' / 'resolved.ston'.
	self withSourceDo: [ Rowan projectTools dependencies resolveIn: directory ].
	contents := lockFile contents.
	self assert: ((RwResolvedDependencies readFrom: lockFile) pinFor: 'base') notNil.
	self handLoad: 'Base' from: 'base' version: '1.0.0'.
	self load: 'DepTestApp'.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: lockFile contents equals: contents.
	self assert: (Rowan image loadedProjectNamed: 'Base') dependencyPinSpec isNil.
	self assert: ((Rowan image loadedProjectNamed: 'Base') requirementOf: 'DepTestApp') isNil.
	self withSourceDo: [ Rowan projectTools dependencies resolveIn: directory ].
	self assert: lockFile contents equals: contents

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testHandLoadedProjectIsNotBlamedOnTheProduct [
	"Base was loaded by hand, not as a dependency: a dependency on it is checked against it, and the refusal says so, without blaming the GemStone product"

	| description |
	self handLoad: 'Base' from: 'base'.
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'base') , ''', #exact : ''1.0.0'' }'
		uses: #('base').
	description := self errorDescriptionOf: [ self load: 'DepTestApp' ].
	self deny: (description includesString: 'GemStone product').
	self assert: (description includesString: '''Base'' is already loaded outside dependency management').
	self assert: (description includesString: '= 1.0.0').
	self assert: (description includesString: 'unknown').
	self assert: (description includesString: 'unload').
	self assert: (self classNamed: 'DepTestApp') isNil

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testHandLoadedProjectWithAnotherNameIsNotReplaced [
	"mcp_server holds the project Mcp, loaded here by hand: once the dependency's project name is known, Mcp is recognized as loaded outside dependency management and not loaded over"

	| description |
	self handLoad: 'Mcp' from: 'mcp_server'.
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'mcp_server') , ''', #exact : ''1.0.0'' }'
		uses: #('mcp_server').
	description := self errorDescriptionOf: [ self load: 'DepTestApp' ].
	self assert: (description includesString: '''Mcp'' is already loaded outside dependency management').
	self assert: (description includesString: '''mcp_server''').
	self assert: (Rowan image loadedProjectNamed: 'Mcp') dependencyPinSpec isNil.
	self assert: (self classNamed: 'DepTestApp') isNil

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testLockFileNotWrittenIntoCheckout [
	"Lib, loaded as a top-level project from a checkout the dependency source made, resolves its dependencies, but its lock file is not written there: the checkout would no longer be clean"

	| checkout loadSpec |
	checkout := source
		checkoutFor: (RwProjectDependency fromSpec: (Dictionary new at: #url put: (self remote: 'lib'); at: #from put: '1.0.0'; yourself))
		commit: libCommit100.
	loadSpec := RwLoadSpecificationV2 new
		projectName: 'Lib';
		projectsHome: checkout parent;
		diskUrl: 'file:' , checkout pathString;
		componentNames: #('Core');
		yourself.
	loadSpec gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1.
	self withSourceDo: [ loadSpec resolveProject load ].
	self assert: (self classNamed: 'DepTestLibCore') notNil.
	self deny: (checkout / 'rowan' / 'resolved.ston') exists

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testLockWrittenBesideHandLoadedProjectIsReproducible [
	"The lock file a load writes in a stone where Base was loaded by hand pins base, exactly as one resolved in a stone without Base"

	| directory lockFile elsewhere |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'base') , ''', #from : ''1.0.0'' }'
		uses: #('base').
	directory := self appDirectoryNamed: 'DepTestApp'.
	lockFile := directory / 'rowan' / 'resolved.ston'.
	self withSourceDo: [ Rowan projectTools dependencies resolveIn: directory ].
	elsewhere := lockFile contents.
	lockFile delete.
	self handLoad: 'Base' from: 'base' version: '1.0.0'.
	self load: 'DepTestApp'.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: lockFile contents equals: elsewhere

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testProductProjectChecked [
	"Rowan came with the product: a requirement on it is checked against the loaded version, and Rowan is neither fetched nor pinned"

	| loaded above within description |
	loaded := Rowan version normalVersion.
	above := (loaded first + 1) printString , '.0.0'.
	within := loaded first printString , '.' , (loaded at: 2) printString , '.0'.
	self writeApp: 'DepTestApp' dependencies: (self rowanRequirement: above) uses: #('Rowan').
	description := self errorDescriptionOf: [ self load: 'DepTestApp' ].
	self assert: (description includesString: 'the GemStone product has the wrong version of').
	self assert: (description includesString: 'Rowan').
	self assert: (description includesString: above).
	self assert: (self classNamed: 'DepTestApp') isNil.
	self writeApp: 'DepTestApp' dependencies: (self rowanRequirement: within) uses: #('Rowan').
	self load: 'DepTestApp'.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'Rowan') isNil.
	self deny: (sandbox / 'cache') exists

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testProductProjectLeftUnchanged [
	"Nothing is written into a project loaded outside dependency management: Rowan's loaded project belongs to SystemUser, and other users may load applications that require it"

	| rowan keysBefore loaded within |
	rowan := Rowan image loadedProjectNamed: 'Rowan'.
	keysBefore := (rowan propertiesForDefinition keys collect: [ :each | each asString ]) asSortedCollection asArray.
	loaded := Rowan version normalVersion.
	within := loaded first printString , '.' , (loaded at: 2) printString , '.0'.
	self writeApp: 'DepTestApp' dependencies: (self rowanRequirement: within) uses: #('Rowan').
	self load: 'DepTestApp'.
	self assert: (self classNamed: 'DepTestApp') notNil.
	self assert: (rowan requirementOf: 'DepTestApp') isNil.
	self
		assert: (rowan propertiesForDefinition keys collect: [ :each | each asString ]) asSortedCollection asArray
		equals: keysBefore

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRemovedDependencyStaysAndIsReported [

	| reports |
	self
		writeApp: 'DepTestApp'
		dependencies:
			'{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }, { #url : ''' , (self remote: 'mcp_server')
				, ''', #exact : ''1.0.0'' }'
		uses: #('lib' 'mcp_server').
	self load: 'DepTestApp'.
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	reports := self reportsDuring: [ self load: 'DepTestApp' ].
	self assert: (self classNamed: 'DepTestMcp') notNil.
	self assert: reports size equals: 1.
	self assert: (reports first includesString: '''Mcp''').
	self assert: (reports first includesString: '''DepTestApp''').
	self deny: ((self requiredByOf: 'Mcp') includes: 'DepTestApp').
	self assert: ((self requiredByOf: 'Lib') includes: 'DepTestApp')

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRemovedLastDependencyStaysAndIsReported [
	"An application that declares no #dependencies any more still drops out of what its former dependencies are required by"

	| reports |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'mcp_server') , ''', #exact : ''1.0.0'' }'
		uses: #('mcp_server').
	self load: 'DepTestApp'.
	self writeApp: 'DepTestApp' dependencies: nil uses: #().
	reports := self reportsDuring: [ self load: 'DepTestApp' ].
	self assert: (self classNamed: 'DepTestMcp') notNil.
	self assert: reports size equals: 1.
	self assert: (reports first includesString: '''Mcp''').
	self assert: (reports first includesString: '''DepTestApp''').
	self assert: (self requiredByOf: 'Mcp') isEmpty

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRequiredByRecorded [
	"Each loaded dependency records the applications that need it, directly or through another dependency"

	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self load: 'DepTestApp'.
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp').
	self assert: (self requiredByOf: 'Base') asArray equals: #('DepTestApp').
	self load: 'DepTestApp2'.
	self assert: (self requiredByOf: 'Lib') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'Base') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'DepTestApp') isEmpty

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRequiredByRecordedByOtherLoads [
	"RwLoadSpecificationV2>>resolve and RwResolvedProjectV2>>loadProjectSet read the project set other ways than #load"

	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self withSourceDo: [ (self loadSpecNamed: 'DepTestApp') resolve load ].
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp').
	self withSourceDo: [ (self loadSpecNamed: 'DepTestApp2') resolveProject loadProjectSet ].
	self assert: (self requiredByOf: 'Lib') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'Base') asArray sort equals: #('DepTestApp' 'DepTestApp2')

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testSecondAppNeedingOtherVersionStops [
	"DepTestApp uses lib 1.1.0; DepTestApp2 needs lib 1.0.0. Loading DepTestApp2 is refused before anything changes."

	| description |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.1.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self load: 'DepTestApp'.
	description := self errorDescriptionOf: [ self load: 'DepTestApp2' ].
	self assert: (description includesString: '''DepTestApp''').
	self assert: (description includesString: '''DepTestApp2''').
	self assert: (description includesString: '= 1.1.0').
	self assert: (description includesString: '= 1.0.0').
	self assert: (description includesString: 'loaded').
	self assert: (self classNamed: 'DepTestApp2') isNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.1.0'.
	self deny: ((self appDirectoryNamed: 'DepTestApp2') / 'rowan' / 'resolved.ston') exists

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testSecondAppReusesSatisfyingVersion [
	"DepTestApp uses lib 1.1.0. DepTestApp2 needs lib from 1.0.0, and its lock file pins 1.0.0: lib stays at 1.1.0, which satisfies it, rather than change under DepTestApp."

	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.1.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib').
	self writeLockTo: (self appDirectoryNamed: 'DepTestApp2') / 'rowan' / 'resolved.ston' projectName: 'DepTestApp2'.
	self load: 'DepTestApp'.
	self load: 'DepTestApp2'.
	self assert: (self classNamed: 'DepTestApp2') notNil.
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.1.0'

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testSharedDependencyKeptAtLoadedVersionIsReported [
	"DepTestApp and DepTestApp2 share lib 1.0.0. DepTestApp's lock file moves lib to 1.1.0, which its requirement allows, but so does 1.0.0, which DepTestApp2 requires: lib stays at 1.0.0, and that is reported"

	| lockFile reports |
	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #from : ''1.0.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	lockFile := (self appDirectoryNamed: 'DepTestApp') / 'rowan' / 'resolved.ston'.
	self writeLockTo: lockFile projectName: 'DepTestApp' libVersion: '1.0.0' commit: libCommit100.
	self load: 'DepTestApp'.
	self load: 'DepTestApp2'.
	self writeLockTo: lockFile projectName: 'DepTestApp' libVersion: '1.1.0' commit: libCommit110.
	reports := self reports: 'stays at' during: [ self load: 'DepTestApp' ].
	self assert: ((self classNamed: 'DepTestLibCore') ifNotNil: [ :class | class version ]) equals: '1.0.0'.
	self assert: reports size equals: 1.
	#('''Lib''' '''DepTestApp2''' '''DepTestApp''' '1.0.0' '1.1.0')
		do: [ :each | self assert: (reports first includesString: each) description: each ]

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> withSourceDo: aBlock [
	"Evaluate aBlock, answering the dependency source from the sandbox to any load in it"

	^ aBlock
		on: RwDependencySourceNotification
		do: [ :notification |
			source projectRoot: notification projectRoot.
			notification resume: source ]

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> writeApp: appName dependencies: dependenciesStringOrNil uses: references [
	"Write the application appName, declaring dependenciesStringOrNil (none when nil), with a Core component that uses references and a class named appName"

	| directory |
	directory := self appDirectoryNamed: appName.
	self
		writeProject: appName
		in: directory
		dependencies: dependenciesStringOrNil
		componentNames: #('Core').
	self
		writeComponent: 'Core'
		in: directory
		dependencies: references
		projectNames: #()
		packageNames: {(appName , '-Core')}.
	self writePackage: appName , '-Core' className: appName version: '1.0.0' in: directory

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> writeLockTo: aFileReference projectName: aProjectName libVersion: aString commit: aCommit [
	"Write the lock file of the project named aProjectName, which pins lib, which that project requires, to aString at aCommit, and base, which lib needs, to 1.0.0"

	RwResolvedDependencies new
		addPin:
				(RwDependencyPin
						fromSpec:
							(Dictionary new
								at: #identity put: 'lib';
								at: #url put: (self remote: 'lib');
								at: #version put: aString;
								at: #commit put: aCommit;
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

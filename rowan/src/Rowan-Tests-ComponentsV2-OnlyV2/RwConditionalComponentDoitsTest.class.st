"
A component's pre-load and post-load doits run exactly when the conditions a load uses select that component, the conditions that decide its packages: a component that is switched off loads no packages and runs no doits.
"
Class {
	#name : 'RwConditionalComponentDoitsTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _addDoitsLogging: componentName to: definedProject [
	definedProject
		addPreloadDoitName: 'doits/preload' , componentName
			withSource: (self _doitSourceLogging: componentName , ' pre')
			toComponentNamed: componentName;
		addPostloadDoitName: 'doits/postload' , componentName
			withSource: (self _doitSourceLogging: componentName , ' post')
			toComponentNamed: componentName
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _doitSourceLogging: aString [
	^ '(SessionTemps current at: #RwConditionalComponentDoitsLog) add: ' , aString printString
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _loadedPackageNamesOf: projectName [
	^ (Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNil: [ #() ]
		ifNotNil: [ :loadedProject | loadedProject packageNames asArray sort ]
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _log [
	^ (SessionTemps current at: #RwConditionalComponentDoitsLog) asArray sort
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _readNestedProjectNamed: projectName [
	"a project written to disk whose load spec names the components Extra and Main (a load spec keeps its component names without duplicates, in no order of its own; written, they are sorted); Main has the subcomponents Alpha and Beta, and Alpha has the subcomponent Zed, all always active; each component has a pre-load and a post-load doit that log that they ran. Answer it read back"

	| projectsHome definedProject resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	projectsHome := self _testRowanProjectsSandbox.
	(projectsHome / projectName) ensureDeleteAll.
	definedProject := (Rowan newProjectNamed: projectName)
		projectsHome: projectsHome;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName;
		repoType: #'disk';
		addLoadComponentNamed: 'Extra';
		addLoadComponentNamed: 'Main';
		addSubcomponentNamed: 'Beta' condition: 'common' comment: '' toComponentNamed: 'Main';
		addSubcomponentNamed: 'Alpha' condition: 'common' comment: '' toComponentNamed: 'Main';
		addSubcomponentNamed: 'Zed' condition: 'common' comment: '' toComponentNamed: 'Alpha';
		addPackagesNamed: #('P-Main') toComponentNamed: 'Main';
		componentNames: #('Extra' 'Main');
		yourself.
	#('Main' 'Extra' 'Alpha' 'Beta' 'Zed')
		do: [ :componentName | self _addDoitsLogging: componentName to: definedProject ].
	resolvedProject := definedProject resolveProject.
	resolvedProject write.
	^ (Rowan
		projectFromUrl:
			'file:' , (resolvedProject specsRoot / projectName , 'ston') pathString
		projectsHome: projectsHome) _concreteProject
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _readProjectNamed: projectName customConditionalAttributes: customConditionalAttributes [
	"a project written to disk with the package P-Core in an always-active Core component, and the package P-Tests in a subcomponent Tests active only under the attribute 'tests'; each component has a pre-load and a post-load doit that log that they ran. Answer it read back with a load spec whose custom conditional attributes are customConditionalAttributes"

	^ self
		_readProjectNamed: projectName
		customConditionalAttributes: customConditionalAttributes
		addTestsComponent: [ :definedProject |
			definedProject
				addSubcomponentNamed: 'Tests'
				condition: 'tests'
				comment: 'tests'
				toComponentNamed: 'Core' ]
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _readProjectNamed: projectName customConditionalAttributes: customConditionalAttributes addTestsComponent: aBlock [
	| projectsHome definedProject resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	projectsHome := self _testRowanProjectsSandbox.
	(projectsHome / projectName) ensureDeleteAll.
	definedProject := (Rowan newProjectNamed: projectName)
		projectsHome: projectsHome;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName;
		repoType: #'disk';
		customConditionalAttributes: customConditionalAttributes;
		addLoadComponentNamed: 'Core';
		addPackagesNamed: #('P-Core') toComponentNamed: 'Core';
		yourself.
	aBlock value: definedProject.
	definedProject
		addPackagesNamed: #('P-Tests') toComponentNamed: 'Tests';
		addPreloadDoitName: 'doits/preloadCore'
			withSource: (self _doitSourceLogging: 'Core pre')
			toComponentNamed: 'Core';
		addPostloadDoitName: 'doits/postloadCore'
			withSource: (self _doitSourceLogging: 'Core post')
			toComponentNamed: 'Core';
		addPreloadDoitName: 'doits/preloadTests'
			withSource: (self _doitSourceLogging: 'Tests pre')
			toComponentNamed: 'Tests';
		addPostloadDoitName: 'doits/postloadTests'
			withSource: (self _doitSourceLogging: 'Tests post')
			toComponentNamed: 'Tests';
		yourself.
	resolvedProject := definedProject resolveProject.
	resolvedProject write.
	^ (Rowan
		projectFromUrl:
			'file:' , (resolvedProject specsRoot / projectName , 'ston') pathString
		projectsHome: projectsHome) _concreteProject
]

{ #category : 'private' }
RwConditionalComponentDoitsTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
]

{ #category : 'running' }
RwConditionalComponentDoitsTest >> setUp [
	super setUp.
	SessionTemps current at: #RwConditionalComponentDoitsLog put: OrderedCollection new
]

{ #category : 'running' }
RwConditionalComponentDoitsTest >> tearDown [
	SessionTemps current removeKey: #RwConditionalComponentDoitsLog ifAbsent: [  ].
	super tearDown
]

{ #category : 'tests' }
RwConditionalComponentDoitsTest >> testDoitsOfAComponentActivatedByTheLoadSpecRun [
	| project |
	project := self
		_readProjectNamed: 'ConditionalDoitsOn'
		customConditionalAttributes: {'tests'}.
	[
	project load.
	self
		assert: (self _loadedPackageNamesOf: 'ConditionalDoitsOn')
			equals: #('P-Core' 'P-Tests');
		assert: self _log
			equals: #('Core post' 'Core pre' 'Tests post' 'Tests pre') ]
		ensure: [ self _unloadProjectNamed: 'ConditionalDoitsOn' ]
]

{ #category : 'tests' }
RwConditionalComponentDoitsTest >> testDoitsOfAComponentActivatedByTheReadRun [
	"a read with attributes the load spec does not record reads the Tests component's packages, and the load loads what was read: its doits run too"

	| project |
	project := self
		_readProjectNamed: 'ConditionalDoitsRead'
		customConditionalAttributes: #().
	project readProjectSet: {'tests'}.
	[
	project load.
	self
		assert: (self _loadedPackageNamesOf: 'ConditionalDoitsRead')
			equals: #('P-Core' 'P-Tests');
		assert: self _log
			equals: #('Core post' 'Core pre' 'Tests post' 'Tests pre') ]
		ensure: [ self _unloadProjectNamed: 'ConditionalDoitsRead' ]
]

{ #category : 'tests' }
RwConditionalComponentDoitsTest >> testDoitsOfAComponentOffByCustomConditionDoNotRun [
	| project |
	project := self
		_readProjectNamed: 'ConditionalDoitsOff'
		customConditionalAttributes: #().
	[
	project load.
	self
		assert: (self _loadedPackageNamesOf: 'ConditionalDoitsOff')
			equals: #('P-Core');
		assert: self _log equals: #('Core post' 'Core pre') ]
		ensure: [ self _unloadProjectNamed: 'ConditionalDoitsOff' ]
]

{ #category : 'tests' }
RwConditionalComponentDoitsTest >> testDoitsOfAComponentOffByPlatformConditionDoNotRun [
	| project |
	project := self
		_readProjectNamed: 'ConditionalDoitsPlatformOff'
		customConditionalAttributes: #()
		addTestsComponent: [ :definedProject |
			definedProject
				addPlatformSubcomponentNamed: 'Tests'
				condition: {'pharo'}
				toComponentNamed: 'Core' ].
	[
	project load.
	self
		assert: (self _loadedPackageNamesOf: 'ConditionalDoitsPlatformOff')
			equals: #('P-Core');
		assert: self _log equals: #('Core post' 'Core pre') ]
		ensure: [ self _unloadProjectNamed: 'ConditionalDoitsPlatformOff' ]
]

{ #category : 'tests' }
RwConditionalComponentDoitsTest >> testDoitsRunInTheOrderOfTheComponentWalk [
	"a component's doits run before those of the components it names, which run in the order it names them (sorted); the load spec's components run in the order it names them"

	| project |
	project := self _readNestedProjectNamed: 'ConditionalDoitsOrder'.
	[
	project load.
	self
		assert: (SessionTemps current at: #RwConditionalComponentDoitsLog) asArray
		equals:
			#('Extra pre' 'Main pre' 'Alpha pre' 'Zed pre' 'Beta pre' 'Extra post' 'Main post' 'Alpha post' 'Zed post' 'Beta post') ]
		ensure: [ self _unloadProjectNamed: 'ConditionalDoitsOrder' ]
]

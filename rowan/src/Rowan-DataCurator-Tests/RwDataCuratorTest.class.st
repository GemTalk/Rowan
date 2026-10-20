"
Set of tests that can be compiled and run as a non-SystemUser user. That means all operations, including the load (see platforms/gemstone/topaz/rowanDataCuratorTestSuite.gs) of the project must be accomplished by referencing only the Published/Globals Rowan classes.
"
Class {
	#name : 'RwDataCuratorTest',
	#superclass : 'TestCase',
	#instVars : [
		'preserveRowanProjectsHome'
	],
	#category : 'Rowan-DataCurator-Tests'
}

{ #category : 'private' }
RwDataCuratorTest >> _testRowanProjectsSandbox [
	"working repository for use as ROWAN_PROJECTS_HOME for tests"

	| rowanProject |
	(System gemEnvironmentVariable: 'ROWAN_PROJECTS_SANDBOX')
		ifNotNil: [ :sandboxPath | ^ sandboxPath asFileReference ].
	rowanProject := Rowan image _projectForNonTestProject: 'Rowan'.
	^ rowanProject repositoryRoot / 'test/testRepositories/repos/'
]

{ #category : 'running' }
RwDataCuratorTest >> setUp [
	| projectsHome |
	super setUp.
	projectsHome := self _testRowanProjectsSandbox.
	preserveRowanProjectsHome := System gemEnvironmentVariable: 'ROWAN_PROJECTS_HOME'.
	System gemEnvironmentVariable: 'ROWAN_PROJECTS_HOME' put: projectsHome pathString.
]

{ #category : 'running' }
RwDataCuratorTest >> tearDown [
	super tearDown.
	System gemEnvironmentVariable: 'ROWAN_PROJECTS_HOME' put: preserveRowanProjectsHome.
]

{ #category : 'tests' }
RwDataCuratorTest >> testCreateProjects [
	"https://github.com/GemTalk/Rowan/issues/510"

	| projectTools projectName projectDef packageName className class project audit classNames extendedClasses componentName |
	projectTools := Rowan projectTools.
	projectName := 'MySampleProject'.
	componentName := 'Core'.
	packageName := projectName , '-Core'.
	className := 'MySampleClass'.

	projectDef := RwResolvedProjectV2 new
		projectName: projectName;
		addLoadComponentNamed: componentName;
		yourself.
	projectDef resolveProject.


	((projectDef addPackageNamed: packageName toComponentNamed: componentName)
		addClassNamed: className
		super: 'Object'
		category: packageName)
		addInstanceMethod: 'foo ^ 1'
		protocol: 'accessing'.
	projectDef load.
	Rowan
		projectNamed: projectName
		ifAbsent: [ 
			self
				assert: false
				description: 'The project ' , projectName printString , ' should exist' ].
	project := Rowan projectNamed: projectName.
	class := Rowan globalNamed: className.
	self assert: class notNil.
	self assert: (class new perform: #'foo') == 1.
	self assert: (audit := project audit) isEmpty.
	classNames := project definedClasses asArray collect: [ :each | each name ].
	self assert: classNames = {(className asSymbol)}.
	extendedClasses := project extendedClasses asArray.
	self assert: extendedClasses = {}.
	project unload.
	Rowan
		projectNamed: projectName
		ifPresent: [ 
			self
				assert: false
				description: 'The project ' , projectName printString , ' should not exist' ]
]

{ #category : 'tests' }
RwDataCuratorTest >> testSessionMethodExtensionOfKernelClass [
	"A session-method extension of a class the loading user cannot write -- a kernel class, when the
		user is not SystemUser -- is registered with that user, not in the class: loading, querying and
		unloading it must not write the class. Run as SystemUser it exercises the ordinary path."

	| projectName packageName componentName resolvedProject extensionDef registered |
	projectName := 'DataCuratorKernelExtension'.
	packageName := projectName , '-Session'.
	componentName := 'Core'.
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ].
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		gemstoneSetDefaultSymbolDictNameTo: 'UserGlobals';
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject
		addPackagesNamed: {packageName} toComponentNamed: componentName;
		gemstoneSetUseSessionMethodsForExtensions: true forPackageNamed: packageName.
	extensionDef := RwClassExtensionDefinition newForClassNamed: 'Association'.
	extensionDef
		addInstanceMethodDefinition:
			(RwMethodDefinition
				newForSource: 'rwDataCuratorProbe ^ 42'
				protocol: '*datacuratorkernelextension-session').
	(resolvedProject packageNamed: packageName) addClassExtensionDefinition: extensionDef.
	[ 
	resolvedProject
		resolveProject;
		load.
	self assert: (Association new rwDataCuratorProbe) equals: 42.
	registered := Rowan image
		loadedClassExtensionsNamed: 'Association'
		ifFound: [ :extensions | extensions detect: [ :each | each loadedPackage name = packageName ] ifNone: [  ] ]
		ifAbsent: [  ].
	self assert: registered notNil.
	(Rowan projectNamed: projectName) unload.
	self
		deny: (Association new respondsTo: #'rwDataCuratorProbe');
		assert:
			(Rowan image
				loadedClassExtensionsNamed: 'Association'
				ifFound: [ :extensions | extensions detect: [ :each | each loadedPackage name = packageName ] ifNone: [  ] ]
				ifAbsent: [  ]) isNil ]
		ensure: [ 
			(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwDataCuratorTest >> testSessionMethodExtensionOfKernelClassReload [
	"Reloading a changed session-method extension of a class the loading user cannot write -- in
		environment 0 and in environment 1 -- installs the new source, and removes one the new
		version no longer has."

	| projectName componentName resolvedProject env0Def env1Def env1 |
	projectName := 'DataCuratorKernelExtensionReload'.
	componentName := 'Core'.
	env1 := GsPackage canUnderstand: #'methodAndCategoryDictionaryFor:environmentId:'.
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ].
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		gemstoneSetDefaultSymbolDictNameTo: 'UserGlobals';
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject
		addPackagesNamed: {(projectName , '-Env0')} toComponentNamed: componentName;
		gemstoneSetUseSessionMethodsForExtensions: true forPackageNamed: projectName , '-Env0'.
	env0Def := RwClassExtensionDefinition newForClassNamed: 'Association'.
	env0Def
		addInstanceMethodDefinition:
				(RwMethodDefinition newForSource: 'rwReloadProbe ^ 42' protocol: '*datacuratorkernelextensionreload-env0');
		addInstanceMethodDefinition:
				(RwMethodDefinition newForSource: 'rwReloadDoomed ^ 0' protocol: '*datacuratorkernelextensionreload-env0').
	(resolvedProject packageNamed: projectName , '-Env0') addClassExtensionDefinition: env0Def.
	env1 ifTrue: [
		resolvedProject
			addPackagesNamed: {(projectName , '-Env1')} toComponentNamed: componentName;
			gemstoneSetUseSessionMethodsForExtensions: true forPackageNamed: projectName , '-Env1';
			gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Env1'.
		env1Def := RwClassExtensionDefinition newForClassNamed: 'Association'.
		env1Def
			addInstanceMethodDefinition:
				(RwMethodDefinition newForSource: 'rwReloadProbeOne ^ 43' protocol: '*datacuratorkernelextensionreload-env1').
		(resolvedProject packageNamed: projectName , '-Env1') addClassExtensionDefinition: env1Def ].
	[ 
	resolvedProject
		resolveProject;
		load.
	self assert: Association new rwReloadProbe equals: 42.
	env0Def
		updateInstanceMethodDefinition:
			(RwMethodDefinition newForSource: 'rwReloadProbe ^ 420' protocol: '*datacuratorkernelextensionreload-env0');
		removeInstanceMethod: #'rwReloadDoomed'.
	env1
		ifTrue: [ 
			env1Def
				updateInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'rwReloadProbeOne ^ 430' protocol: '*datacuratorkernelextensionreload-env1') ].
	resolvedProject load.
	self
		assert: Association new rwReloadProbe equals: 420;
		deny: (Association new respondsTo: #'rwReloadDoomed').
	env1
		ifTrue: [ 
			self
				assert: (Association compiledMethodAt: #'rwReloadProbeOne' environmentId: 1 otherwise: nil) sourceString
				equals: 'rwReloadProbeOne ^ 430' ] ]
		ensure: [ 
			(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]
]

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

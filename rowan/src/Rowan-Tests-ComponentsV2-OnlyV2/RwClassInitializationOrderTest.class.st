"
A class definition may name the classes whose class-side initializers must run before its own (RwClassDefinition>>initializeAfter). The names are written in the class's Tonel file, read back, and kept on the loaded class, so that a definition read from the image answers them too.
"
Class {
	#name : 'RwClassInitializationOrderTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwClassInitializationOrderTest >> _projectNamed: projectName [
	"a project with one package, P-Core, holding the class InitOrderFirst and the class InitOrderSecond, which is to be initialized after 'Other'"

	| packageName resolvedProject secondDef |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	packageName := projectName , '-Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		addLoadComponentNamed: 'Core';
		yourself.
	resolvedProject addPackagesNamed: {packageName} toComponentNamed: 'Core'.
	(resolvedProject packageNamed: packageName)
		addClassDefinition:
			(RwClassDefinition
				newForClassNamed: 'InitOrderFirst'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: packageName
				comment: ''
				pools: #()
				type: 'normal').
	secondDef := RwClassDefinition
		newForClassNamed: 'InitOrderSecond'
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	secondDef initializeAfter: #('Other').
	(resolvedProject packageNamed: packageName) addClassDefinition: secondDef.
	resolvedProject resolveProject.
	^ resolvedProject
]

{ #category : 'private' }
RwClassInitializationOrderTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testInitializeAfterAccessors [
	| definition |
	definition := RwClassDefinition
		newForClassNamed: 'InitOrderAccessors'
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: 'P-Core'
		comment: ''
		pools: #()
		type: 'normal'.
	self assert: definition initializeAfter equals: #().
	definition initializeAfter: #('Other' 'Another').
	self assert: definition initializeAfter equals: #('Other' 'Another').
	definition initializeAfter: #().
	self
		assert: definition initializeAfter equals: #();
		deny: (definition properties includesKey: #'initializeafter')
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testInitializeAfterRoundTrip [
	| projectName packageName resolvedProject reread classFile |
	projectName := 'InitOrderRoundTrip'.
	packageName := projectName , '-Core'.
	resolvedProject := self _projectNamed: projectName.
	[ 
	resolvedProject export.
	classFile := resolvedProject packagesRoot / packageName / 'InitOrderSecond.class.st'.
	self assert: (classFile contents includesString: '#initializeAfter').
	classFile := resolvedProject packagesRoot / packageName / 'InitOrderFirst.class.st'.
	self deny: (classFile contents includesString: '#initializeAfter').
	reread := resolvedProject read.
	self
		assert:
			((reread packageNamed: packageName) classDefinitions at: 'InitOrderSecond')
				initializeAfter
		equals: #('Other');
		assert:
			((reread packageNamed: packageName) classDefinitions at: 'InitOrderFirst')
				initializeAfter
		equals: #() ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testInitializeAfterSurvivesLoad [
	| projectName packageName resolvedProject loadedDefinition modification |
	projectName := 'InitOrderLoad'.
	packageName := projectName , '-Core'.
	resolvedProject := self _projectNamed: projectName.
	[ 
	resolvedProject load.
	loadedDefinition := (Rowan image loadedProjectNamed: projectName) asDefinition.
	self
		assert:
			((loadedDefinition packageNamed: packageName) classDefinitions at: 'InitOrderSecond')
				initializeAfter
		equals: #('Other').
	modification := resolvedProject asDefinition
		compareAgainstBase: (Rowan image loadedProjectNamed: projectName) asDefinition.
	self assert: modification isEmpty ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

"
A class definition may name the classes whose class-side initializers must run before its own (RwClassDefinition>>initializeAfter). The names are written in the class's Tonel file, read back, and kept on the loaded class, so that a definition read from the image answers them too.

A load runs a class's class-side initializer after those of its superclasses, of the classes it names in initializeAfter, and of the classes its initializer refers to; otherwise in alphabetical order. The tests' initializers log their class names in (SessionTemps current at: #RwInitOrderLog).
"
Class {
	#name : 'RwClassInitializationOrderTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwClassInitializationOrderTest >> _classDefinitionFrom: aSpec inPackage: packageName [
	"aSpec is {class name. superclass name. initializeAfter. statements run by the class-side initialize before it logs the class name. other class-side method sources}"

	| classDefinition |
	classDefinition := RwClassDefinition
		newForClassNamed: (aSpec at: 1)
		super: (aSpec at: 2)
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	classDefinition initializeAfter: (aSpec at: 3).
	classDefinition
		addClassMethodDefinition:
			(RwMethodDefinition
				newForSource: (self _initializeSourceFor: (aSpec at: 1) doing: (aSpec at: 4))
				protocol: 'initialization').
	(aSpec at: 5)
		do: [ :source | 
			classDefinition
				addClassMethodDefinition: (RwMethodDefinition newForSource: source protocol: 'initialization') ].
	^ classDefinition
]

{ #category : 'private' }
RwClassInitializationOrderTest >> _initializeSourceFor: className doing: statements [
	^ 'initialize ' , statements , ' (SessionTemps current at: #RwInitOrderLog) add: ' , className printString
]

{ #category : 'private' }
RwClassInitializationOrderTest >> _loadAndLogProjectNamed: projectName classes: classSpecs [
	"Answer the class names in the order their class-side initializers ran"

	(self _projectNamed: projectName classes: classSpecs)
		resolveProject;
		load.
	^ self _log
]

{ #category : 'private' }
RwClassInitializationOrderTest >> _log [
	^ (SessionTemps current at: #'RwInitOrderLog') asArray
]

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
RwClassInitializationOrderTest >> _projectNamed: projectName classes: classSpecs [
	"a project with one package, <projectName>-Core, holding a class for each of classSpecs (see _classDefinitionFrom:inPackage:)"

	| packageName resolvedProject |
	self _unloadProjectNamed: projectName.
	packageName := projectName , '-Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		addLoadComponentNamed: 'Core';
		yourself.
	resolvedProject addPackagesNamed: {packageName} toComponentNamed: 'Core'.
	classSpecs
		do: [ :aSpec | 
			(resolvedProject packageNamed: packageName)
				addClassDefinition: (self _classDefinitionFrom: aSpec inPackage: packageName) ].
	^ resolvedProject
]

{ #category : 'private' }
RwClassInitializationOrderTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
]

{ #category : 'running' }
RwClassInitializationOrderTest >> setUp [
	super setUp.
	SessionTemps current at: #'RwInitOrderLog' put: OrderedCollection new
]

{ #category : 'running' }
RwClassInitializationOrderTest >> tearDown [
	SessionTemps current removeKey: #'RwInitOrderLog' ifAbsent: [  ].
	super tearDown
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testBlackListedProjectStillSkips [
	| projectName |
	projectName := 'RwIoBlackListed'.
	Rowan automaticClassInitializationBlackList add: projectName.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoA'. 'Object'. #(). 'RwIoB yourself.'. #()}.
					{'RwIoB'. 'Object'. #(). ''. #()}})
		equals: #() ]
		ensure: [ 
			Rowan automaticClassInitializationBlackList remove: projectName ifAbsent: [  ].
			self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testBlackListedProjectWithDeclaredCycleLoads [
	"no initializer of a black-listed project runs, so their order is not checked"

	| projectName |
	projectName := 'RwIoBlackListedCycle'.
	Rowan automaticClassInitializationBlackList add: projectName.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoA'. 'Object'. #('RwIoB'). ''. #()}.
					{'RwIoB'. 'Object'. #('RwIoA'). ''. #()}})
		equals: #().
	self assert: (Rowan globalNamed: 'RwIoA') notNil ]
		ensure: [ 
			Rowan automaticClassInitializationBlackList remove: projectName ifAbsent: [  ].
			self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testDeclaredCycleIsAnError [
	| projectName resolvedProject messageText |
	projectName := 'RwIoDeclaredCycle'.
	resolvedProject := self
		_projectNamed: projectName
		classes:
			{{'RwIoA'. 'Object'. #('RwIoB'). ''. #()}.
			{'RwIoB'. 'Object'. #('RwIoA'). ''. #()}}.
	[ 
	messageText := [ 
	resolvedProject
		resolveProject;
		load.
	nil ]
		on: Error
		do: [ :ex | ex return: ex messageText ].
	self
		assert: messageText notNil;
		assert: (messageText includesString: 'RwIoA');
		assert: (messageText includesString: 'RwIoB');
		assert: self _log equals: #().
	"the cycle is found before the image is changed"
	self
		assert: (Rowan globalNamed: 'RwIoA') isNil;
		assert: (Rowan globalNamed: 'RwIoB') isNil;
		assert: (Rowan image loadedProjectNamed: projectName ifAbsent: [  ]) isNil ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testDeclaredCycleThroughExtensionIsAnError [
	"RwIoB's initializer is an extension; the cycle is found from RwIoB's definition in the load, before the image is changed"

	| projectName extensionPackageName resolvedProject classDefinition extension messageText |
	projectName := 'RwIoDeclaredExtensionCycle'.
	extensionPackageName := projectName , '-Extensions'.
	resolvedProject := self
		_projectNamed: projectName
		classes: {{'RwIoC'. 'Object'. #('RwIoB'). ''. #()}}.
	classDefinition := RwClassDefinition
		newForClassNamed: 'RwIoB'
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: projectName , '-Core'
		comment: ''
		pools: #()
		type: 'normal'.
	classDefinition initializeAfter: #('RwIoC').
	(resolvedProject packageNamed: projectName , '-Core') addClassDefinition: classDefinition.
	resolvedProject addPackagesNamed: {extensionPackageName} toComponentNamed: 'Core'.
	extension := RwClassExtensionDefinition newForClassNamed: 'RwIoB'.
	extension
		addClassMethodDefinition:
			(RwMethodDefinition
				newForSource: (self _initializeSourceFor: 'RwIoB' doing: '')
				protocol: 'initialization').
	(resolvedProject packageNamed: extensionPackageName) addClassExtensionDefinition: extension.
	[ 
	messageText := [ 
	resolvedProject
		resolveProject;
		load.
	nil ]
		on: Error
		do: [ :ex | ex return: ex messageText ].
	self
		assert: messageText notNil;
		assert: (messageText includesString: 'RwIoB');
		assert: (messageText includesString: 'RwIoC');
		assert: (Rowan globalNamed: 'RwIoB') isNil;
		assert: (Rowan globalNamed: 'RwIoC') isNil ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testDeclaredInitializeAfter [
	| projectName |
	projectName := 'RwIoDeclared'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoA'. 'Object'. #('RwIoB'). ''. #()}.
					{'RwIoB'. 'Object'. #(). ''. #()}})
		equals: #('RwIoB' 'RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testDeclaredInitializeAfterOfExtendedClass [
	| projectName extensionPackageName resolvedProject classDefinition extension |
	projectName := 'RwIoDeclaredExtension'.
	extensionPackageName := projectName , '-Extensions'.
	resolvedProject := self
		_projectNamed: projectName
		classes: {{'RwIoC'. 'Object'. #(). ''. #()}}.
	classDefinition := RwClassDefinition
		newForClassNamed: 'RwIoB'
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: projectName , '-Core'
		comment: ''
		pools: #()
		type: 'normal'.
	classDefinition initializeAfter: #('RwIoC').
	(resolvedProject packageNamed: projectName , '-Core') addClassDefinition: classDefinition.
	resolvedProject addPackagesNamed: {extensionPackageName} toComponentNamed: 'Core'.
	extension := RwClassExtensionDefinition newForClassNamed: 'RwIoB'.
	extension
		addClassMethodDefinition:
			(RwMethodDefinition
				newForSource: (self _initializeSourceFor: 'RwIoB' doing: '')
				protocol: 'initialization').
	(resolvedProject packageNamed: extensionPackageName) addClassExtensionDefinition: extension.
	[ 
	resolvedProject
		resolveProject;
		load.
	self assert: self _log equals: #('RwIoC' 'RwIoB') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testExtensionInitializerIsOrdered [
	| projectName extensionPackageName resolvedProject extension |
	projectName := 'RwIoExtension'.
	extensionPackageName := projectName , '-Extensions'.
	resolvedProject := self
		_projectNamed: projectName
		classes: {{'RwIoC'. 'Object'. #(). ''. #()}}.
	(resolvedProject packageNamed: projectName , '-Core')
		addClassDefinition:
			(RwClassDefinition
				newForClassNamed: 'RwIoB'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal').
	resolvedProject addPackagesNamed: {extensionPackageName} toComponentNamed: 'Core'.
	extension := RwClassExtensionDefinition newForClassNamed: 'RwIoB'.
	extension
		addClassMethodDefinition:
			(RwMethodDefinition
				newForSource: (self _initializeSourceFor: 'RwIoB' doing: 'RwIoC yourself.')
				protocol: 'initialization').
	(resolvedProject packageNamed: extensionPackageName) addClassExtensionDefinition: extension.
	[ 
	resolvedProject
		resolveProject;
		load.
	self assert: self _log equals: #('RwIoC' 'RwIoB') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testInferredCycleIsBroken [
	| projectName |
	projectName := 'RwIoInferredCycle'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoB'. 'Object'. #(). 'RwIoA yourself.'. #()}.
					{'RwIoA'. 'Object'. #('RwIoB'). 'RwIoB yourself.'. #()}})
		equals: #('RwIoB' 'RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testInferredReference [
	| projectName |
	projectName := 'RwIoInferred'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoA'. 'Object'. #(). 'RwIoB yourself.'. #()}.
					{'RwIoB'. 'Object'. #(). ''. #()}})
		equals: #('RwIoB' 'RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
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

{ #category : 'tests' }
RwClassInitializationOrderTest >> testReferenceOutsideTheLoadIsIgnored [
	| projectName |
	projectName := 'RwIoOutside'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes: {{'RwIoA'. 'Object'. #(). 'OrderedCollection new.'. #()}})
		equals: #('RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testSelfSendIsFollowed [
	| projectName |
	projectName := 'RwIoSelfSend'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoA'. 'Object'. #(). 'self setUp.'. #('setUp ^ [ RwIoB ] value')}.
					{'RwIoB'. 'Object'. #(). ''. #()}})
		equals: #('RwIoB' 'RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testSuperclassStillFirst [
	| projectName |
	projectName := 'RwIoSuperclass'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoB'. 'Object'. #(). ''. #()}.
					{'RwIoA'. 'RwIoB'. #(). ''. #()}})
		equals: #('RwIoB' 'RwIoA') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

{ #category : 'tests' }
RwClassInitializationOrderTest >> testUnrelatedAreAlphabetical [
	| projectName |
	projectName := 'RwIoUnrelated'.
	[ 
	self
		assert:
			(self
				_loadAndLogProjectNamed: projectName
				classes:
					{{'RwIoC'. 'Object'. #(). ''. #()}.
					{'RwIoA'. 'Object'. #(). ''. #()}.
					{'RwIoB'. 'Object'. #(). ''. #()}})
		equals: #('RwIoA' 'RwIoB' 'RwIoC') ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

"
The names of a class's (or trait's) class variables have no order, so Rowan keeps them sorted. The
audit must not take a different order of the same names for a change: a loaded class sorted under
one collation (a session in Unicode comparison mode, say) and audited under another would otherwise
report its class variables as changed. These tests put the loaded names in another order directly,
never with Unicode comparison mode, a database-wide setting.
"
Class {
	#name : 'RwAuditClassVariableOrderTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwAuditClassVariableOrderTest >> _auditDetailsOf: projectName [
	"every detail the audit of the named project reports"

	| details addDetails |
	details := OrderedCollection new.
	addDetails := nil.
	addDetails := [ :each |
	(each isKindOf: RwAuditDetail)
		ifTrue: [ details add: each ]
		ifFalse: [ each do: [ :element | addDetails value: element ] ] ].
	addDetails value: (Rowan projectNamed: projectName) audit.
	^ details
]

{ #category : 'private' }
RwAuditClassVariableOrderTest >> _loadedClassNamed: className [
	^ Rowan image loadedClassForClass: (Rowan globalNamed: className) ifAbsent: [  ]
]

{ #category : 'private' }
RwAuditClassVariableOrderTest >> _loadedTraitNamed: traitName [
	^ Rowan image loadedTraitForTrait: (Rowan globalNamed: traitName) ifAbsent: [  ]
]

{ #category : 'private' }
RwAuditClassVariableOrderTest >> _loadProjectNamed: projectName [
	"a class <projectName>Class with the class variables Alpha, beta and Gamma, and a trait
		<projectName>Trait with the same class variables"

	| componentName resolvedProject packageName classDef traitDef |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	componentName := 'Core'.
	packageName := projectName , '-Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1;
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject addPackagesNamed: {packageName} toComponentNamed: componentName.
	classDef := RwClassDefinition
		newForClassNamed: projectName , 'Class'
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #('Alpha' 'beta' 'Gamma')
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	(resolvedProject packageNamed: packageName) addClassDefinition: classDef.
	self _traitsSupported
		ifTrue: [
			traitDef := RwTraitDefinition
				newForTraitNamed: projectName , 'Trait'
				instvars: #()
				classinstvars: #()
				classvars: #('Alpha' 'beta' 'Gamma')
				category: packageName.
			(resolvedProject packageNamed: packageName) addTraitDefinition: traitDef ].
	resolvedProject
		resolveProject;
		load.
	^ resolvedProject
]

{ #category : 'private' }
RwAuditClassVariableOrderTest >> _traitsSupported [
	"traits arrived in GemStone 3.7.2"

	^ (Rowan globalNamed: 'Trait') notNil
]

{ #category : 'tests' }
RwAuditClassVariableOrderTest >> testAuditClassVariablesAddedIsReported [
	"a class variable the class has and the loaded class does not is a change"

	| projectName loadedClass |
	projectName := 'AuditClassVarAdded'.
	self _loadProjectNamed: projectName.
	[
	loadedClass := self _loadedClassNamed: projectName , 'Class'.
	loadedClass
		propertyAt: #'classvars'
		put: (loadedClass classClassVarNames reject: [ :each | each = 'beta' ]).
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each reason ]) asArray
		equals: #(#'differentClassVars') ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwAuditClassVariableOrderTest >> testAuditClassVariablesInAnotherOrder [
	"the same class variable names, in another order, are no change"

	| projectName loadedClass |
	projectName := 'AuditClassVarOrder'.
	self _loadProjectNamed: projectName.
	[
	loadedClass := self _loadedClassNamed: projectName , 'Class'.
	loadedClass
		propertyAt: #'classvars'
		put: loadedClass classClassVarNames reverse.
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwAuditClassVariableOrderTest >> testAuditClassVariablesRemovedIsReported [
	"a class variable the loaded class has and the class does not is a change"

	| projectName loadedClass |
	projectName := 'AuditClassVarRemoved'.
	self _loadProjectNamed: projectName.
	[
	loadedClass := self _loadedClassNamed: projectName , 'Class'.
	loadedClass
		propertyAt: #'classvars'
		put: (loadedClass classClassVarNames copyWith: 'Delta').
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each reason ]) asArray
		equals: #(#'differentClassVars') ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwAuditClassVariableOrderTest >> testAuditTraitClassVariablesInAnotherOrder [
	"the same trait class variable names, in another order, are no change; another name is"

	| projectName loadedTrait names |
	self _traitsSupported
		ifFalse: [ ^ self ].
	projectName := 'AuditTraitClassVarOrder'.
	self _loadProjectNamed: projectName.
	[
	loadedTrait := self _loadedTraitNamed: projectName , 'Trait'.
	names := loadedTrait classVarNames.
	self assert: names size equals: 3.
	loadedTrait propertyAt: #'classvars' put: names reverse.
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #().
	loadedTrait propertyAt: #'classvars' put: (names copyWith: 'Delta').
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each reason ]) asArray
		equals: #(#'differentClassVars') ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

"
Loading a class that already exists, unpackaged, adopts it into the package that defines it, in the symbol dictionary that package is loaded into -- also when the package is new in the load and its symbol dictionary is not the project's default, which the loaded project, still as it was before the load, does not know yet.
"
Class {
	#name : 'RwAdoptDuringLoadTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwAdoptDuringLoadTest >> _classDefinitionNamed: className category: category [

	^ RwClassDefinition
		newForClassNamed: className
		super: 'Object'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: category
		comment: ''
		pools: #()
		type: 'normal'
]

{ #category : 'private' }
RwAdoptDuringLoadTest >> _projectNamed: projectName withExtraPackage: aBool [
	"a project whose package <projectName>-Core, in the default symbol dictionary, defines
		<projectName>Core, and, when aBool, whose package <projectName>-Extra, in another symbol
		dictionary, defines <projectName>Extra"

	| componentName resolvedProject |
	componentName := 'Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1;
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject addPackagesNamed: {(projectName , '-Core')} toComponentNamed: componentName.
	(resolvedProject packageNamed: projectName , '-Core')
		addClassDefinition: (self _classDefinitionNamed: projectName , 'Core' category: projectName , '-Core').
	aBool
		ifTrue: [
			resolvedProject
				addPackagesNamed: {(projectName , '-Extra')} toComponentNamed: componentName;
				gemstoneSetSymbolDictName: self _symbolDictionaryName2 forPackageNamed: projectName , '-Extra'.
			(resolvedProject packageNamed: projectName , '-Extra')
				addClassDefinition: (self _classDefinitionNamed: projectName , 'Extra' category: projectName , '-Extra') ].
	^ resolvedProject
]

{ #category : 'tests' }
RwAdoptDuringLoadTest >> testExtensionInAnotherPackageTakesOverAnAdoptedMethod [
	"a class already there unpackaged, with a method #foo, is adopted, with #foo, into the package
		defining it; another package of the load defines #foo as an extension of it, so #foo ends
		up in that package alone"

	| projectName componentName resolvedProject dict1 unpackaged extension foo audit |
	projectName := 'AdoptDuringLoadExt'.
	componentName := 'Core'.
	dict1 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	unpackaged := Object
		subclass: projectName , 'Class'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: dict1
		options: #().
	unpackaged compileMethod: 'foo ^ 1' dictionaries: System myUserProfile symbolList category: 'other'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1;
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject
		addPackagesNamed: {(projectName , '-A'). (projectName , '-B')}
		toComponentNamed: componentName.
	(resolvedProject packageNamed: projectName , '-A')
		addClassDefinition: (self _classDefinitionNamed: projectName , 'Class' category: projectName , '-A').
	extension := RwClassExtensionDefinition newForClassNamed: projectName , 'Class'.
	extension addInstanceMethodDefinition: (RwMethodDefinition newForSource: 'foo ^ 2' protocol: '*' , projectName asLowercase , '-b').
	(resolvedProject packageNamed: projectName , '-B') addClassExtensionDefinition: extension.
	[
	resolvedProject
		resolveProject;
		load.
	foo := unpackaged compiledMethodAt: #'foo'.
	self
		assert: (dict1 at: (projectName , 'Class') asSymbol) identical: unpackaged;
		assert: (unpackaged new perform: #'foo') equals: 2;
		assert: foo _origin loadedPackage name equals: projectName , '-B';
		deny: ((Rowan image loadedClassForClass: unpackaged ifAbsent: [  ]) loadedInstanceMethods includesKey: #'foo').
	self assert: (audit := Rowan projectTools audit auditForProjectNamed: projectName) isEmpty ]
		ensure: [
			(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwAdoptDuringLoadTest >> testNewPackageInAnotherMethodEnvironmentAdoptsItsUnpackagedClass [
	"a reload that adds a package whose methods are in environment 1 adopts the package's class,
		already there unpackaged, with its environment-1 methods"

	| projectName dict1 unpackaged resolvedProject packageName |
	projectName := 'AdoptDuringLoadEnv'.
	packageName := projectName , '-Env1'.
	(self _projectNamed: projectName withExtraPackage: false)
		resolveProject;
		load.
	[
	dict1 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	unpackaged := Object
		subclass: projectName , 'Class'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: dict1
		options: #().
	unpackaged
		compileMethod: 'one ^1'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 1.
	resolvedProject := self _projectNamed: projectName withExtraPackage: false.
	resolvedProject
		addPackagesNamed: {packageName} toComponentNamed: 'Core';
		gemstoneSetMethodEnv: 1 forPackageNamed: packageName.
	(resolvedProject packageNamed: packageName)
		addClassDefinition: (self _classDefinitionNamed: projectName , 'Class' category: packageName).
	resolvedProject
		resolveProject;
		load.
	self
		assert: (dict1 at: (projectName , 'Class') asSymbol) identical: unpackaged;
		assert: (unpackaged compiledMethodAt: #'one' environmentId: 1) rowanPackageName
			equals: packageName;
		assert: (Rowan projectTools audit auditForProjectNamed: projectName) isEmpty ]
		ensure: [
			(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwAdoptDuringLoadTest >> testNewPackageInAnotherSymbolDictionaryAdoptsItsUnpackagedClass [
	"a reload that adds a package mapped to a symbol dictionary other than the project's default
		adopts the package's class, already there unpackaged, as it is"

	| projectName dict2 unpackaged |
	projectName := 'AdoptDuringLoad'.
	(self _projectNamed: projectName withExtraPackage: false)
		resolveProject;
		load.
	[
	dict2 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName2.
	unpackaged := Object
		subclass: projectName , 'Extra'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: dict2
		options: #().
	(self _projectNamed: projectName withExtraPackage: true)
		resolveProject;
		load.
	self
		assert: (dict2 at: (projectName , 'Extra') asSymbol) identical: unpackaged;
		assert: unpackaged classHistory size equals: 1;
		assert: (Rowan image loadedClassForClass: unpackaged ifAbsent: [  ]) loadedPackage name
			equals: projectName , '-Extra' ]
		ensure: [
			(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ] ]
]

"
A package whose classes shadow globals (gemstoneSetShadowsGlobals:forPackageNamed:) defines new globals in its own symbol dictionary: a class of the same name in another symbol dictionary -- another project's, or unmanaged -- is a different global, and loading must neither replace it, version it, take it over nor adopt it. Without the setting, Rowan takes over and adopts by name as before (RwRowanSample9Test>>testIssue230, >>testIssue208_adopt_load).
"
Class {
	#name : 'RwSameNameClassTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwSameNameClassTest >> _loadProjectNamed: projectName className: className symbolDictName: symbolDictName shadowsGlobals: aBool [
	"load a project with one class, className, in the symbol dictionary symbolDictName"

	| componentName packageName resolvedProject classDef |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	componentName := 'Core'.
	packageName := projectName , '-Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: symbolDictName;
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject
		addPackagesNamed: {packageName} toComponentNamed: componentName;
		gemstoneSetShadowsGlobals: aBool forPackageNamed: packageName.
	classDef := RwClassDefinition
		newForClassNamed: className
		super: 'Object'
		instvars: #('a')
		classinstvars: #()
		classvars: #()
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	(resolvedProject packageNamed: packageName) addClassDefinition: classDef.
	resolvedProject
		resolveProject;
		load.
	^ resolvedProject
]

{ #category : 'private' }
RwSameNameClassTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwSameNameClassTest >> testNewClassBesideAnotherProjectsClass [
	"another project's class of the same name, in a symbol dictionary later in the symbol list, stays
		that project's class; the loaded class is a new class in its own dictionary"

	| dict1 dict2 owned newcomer |
	"newOrExistingSymbolDictionaryNamed: appends, so creating dict1 first puts it earlier in the symbol list"
	dict1 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	self
		_loadProjectNamed: 'SameNameOwner'
		className: 'SameNameManaged'
		symbolDictName: self _symbolDictionaryName2
		shadowsGlobals: false.
	dict2 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName2.
	owned := dict2 at: #'SameNameManaged'.
	[
	self
		_loadProjectNamed: 'SameNameNewcomer'
		className: 'SameNameManaged'
		symbolDictName: self _symbolDictionaryName1
		shadowsGlobals: true.
	newcomer := dict1 at: #'SameNameManaged'.
	self
		assert: (dict2 at: #'SameNameManaged') identical: owned;
		deny: newcomer == owned;
		assert: owned classHistory size equals: 1;
		assert: newcomer classHistory size equals: 1;
		assert: (Rowan image loadedClassForClass: owned ifAbsent: [  ]) loadedProject name
			equals: 'SameNameOwner';
		assert: (Rowan image loadedClassForClass: newcomer ifAbsent: [  ]) loadedProject name
			equals: 'SameNameNewcomer' ]
		ensure: [
			self _unloadProjectNamed: 'SameNameNewcomer'.
			self _unloadProjectNamed: 'SameNameOwner' ]
]

{ #category : 'tests' }
RwSameNameClassTest >> testNewClassBesideUnmanagedClass [
	"an unmanaged class of the same name, in a symbol dictionary later in the symbol list, keeps its
		binding and its class history; the loaded class is a new class, not a new version of it"

	| dict1 dict2 unmanaged loaded |
	"newOrExistingSymbolDictionaryNamed: appends, so creating dict1 first puts it earlier in the symbol list"
	dict1 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	dict2 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName2.
	unmanaged := Object
		subclass: 'SameNameClass'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: dict2
		options: #().
	[ 
	self
		_loadProjectNamed: 'SameNameUnmanaged'
		className: 'SameNameClass'
		symbolDictName: self _symbolDictionaryName1
		shadowsGlobals: true.
	loaded := dict1 at: #'SameNameClass'.
	self
		assert: (dict2 at: #'SameNameClass') identical: unmanaged;
		deny: loaded == unmanaged;
		assert: unmanaged classHistory size equals: 1;
		assert: loaded classHistory size equals: 1;
		assert: loaded instVarNames equals: #(#'a') ]
		ensure: [ self _unloadProjectNamed: 'SameNameUnmanaged' ]
]

{ #category : 'tests' }
RwSameNameClassTest >> testSuperclassFromAnotherSymbolDictionary [
	"gs_superclassDictionary names the dictionary of a superclass whose bare name would resolve to a
		different class -- here the project's own SameNameRoot, which comes earlier in the symbol list
		and is itself a subclass of SameNameBase"

	| dict1 dict2 root projectName packageName componentName resolvedProject baseDef rootDef base ownRoot loadedDefinition rereadDefinition |
	dict1 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	dict2 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName2.
	root := Object
		subclass: 'SameNameRoot'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: dict2
		options: #().
	projectName := 'SameNameSuperclass'.
	packageName := projectName , '-Core'.
	componentName := 'Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1;
		addLoadComponentNamed: componentName;
		yourself.
	resolvedProject
		addPackagesNamed: {packageName} toComponentNamed: componentName;
		gemstoneSetShadowsGlobals: true forPackageNamed: packageName.
	baseDef := RwClassDefinition
		newForClassNamed: 'SameNameBase'
		super: 'SameNameRoot'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	baseDef gs_superclassDictionary: self _symbolDictionaryName2.
	rootDef := RwClassDefinition
		newForClassNamed: 'SameNameRoot'
		super: 'SameNameBase'
		instvars: #()
		classinstvars: #()
		classvars: #()
		category: packageName
		comment: ''
		pools: #()
		type: 'normal'.
	(resolvedProject packageNamed: packageName)
		addClassDefinition: baseDef;
		addClassDefinition: rootDef.
	[ 
	resolvedProject
		resolveProject;
		load.
	base := dict1 at: #'SameNameBase'.
	ownRoot := dict1 at: #'SameNameRoot'.
	self
		assert: base superclass identical: root;
		assert: ownRoot superclass identical: base;
		assert: (dict2 at: #'SameNameRoot') identical: root.

	"an unchanged reload must not see a superclass change"
	resolvedProject load.
	self
		assert: (dict1 at: #'SameNameBase') identical: base;
		assert: base classHistory size equals: 1;
		assert: ownRoot classHistory size equals: 1.

	loadedDefinition := (Rowan image loadedProjectNamed: projectName) asDefinition.
	self
		assert:
			((loadedDefinition packageNamed: packageName) classDefinitions at: 'SameNameBase')
				gs_superclassDictionary
		equals: self _symbolDictionaryName2 asString.

	"and through Tonel on disk"
	resolvedProject export.
	rereadDefinition := resolvedProject read.
	self
		assert:
			((rereadDefinition packageNamed: packageName) classDefinitions at: 'SameNameBase')
				gs_superclassDictionary
		equals: self _symbolDictionaryName2 asString;
		assert:
			((rereadDefinition packageNamed: packageName) classDefinitions at: 'SameNameRoot')
				gs_superclassDictionary isNil ]
		ensure: [ self _unloadProjectNamed: projectName ]
]

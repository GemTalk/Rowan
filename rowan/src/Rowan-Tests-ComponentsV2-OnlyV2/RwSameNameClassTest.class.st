"
A class is a binding in ONE symbol dictionary. A class of the same name in another symbol dictionary is a different global: loading a class must neither replace it, version it, nor take it over from its project.
"
Class {
	#name : 'RwSameNameClassTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwSameNameClassTest >> _loadProjectNamed: projectName className: className symbolDictName: symbolDictName [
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
	resolvedProject addPackagesNamed: {packageName} toComponentNamed: componentName.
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
		symbolDictName: self _symbolDictionaryName2.
	dict2 := Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName2.
	owned := dict2 at: #'SameNameManaged'.
	[
	self
		_loadProjectNamed: 'SameNameNewcomer'
		className: 'SameNameManaged'
		symbolDictName: self _symbolDictionaryName1.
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
		symbolDictName: self _symbolDictionaryName1.
	loaded := dict1 at: #'SameNameClass'.
	self
		assert: (dict2 at: #'SameNameClass') identical: unmanaged;
		deny: loaded == unmanaged;
		assert: unmanaged classHistory size equals: 1;
		assert: loaded classHistory size equals: 1;
		assert: loaded instVarNames equals: #(#'a') ]
		ensure: [ self _unloadProjectNamed: 'SameNameUnmanaged' ]
]

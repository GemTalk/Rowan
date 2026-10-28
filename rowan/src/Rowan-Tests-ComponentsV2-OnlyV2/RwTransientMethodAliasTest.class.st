"
A session's transient method dictionary can map a selector to a method whose own selector is a
different one: in Unicode comparison mode the kernel maps #=, #<, #> and the _idxPrimCompare*
selectors of the string classes to their _unicode* methods. Such an entry is an alias, not the
method stored under the selector. These tests simulate one on a test class, in this session only,
and remove it again in tearDown.
"
Class {
	#name : 'RwTransientMethodAliasTest',
	#superclass : 'RwAbstractTest',
	#instVars : [
		'aliased'
	],
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwTransientMethodAliasTest >> _alias: aSelector to: targetSelector in: aBehavior [
	"make the session's transient method dictionary of aBehavior map aSelector to the method
		stored under targetSelector, as Unicode comparison mode does for the string classes"

	aliased := true.
	GsPackagePolicy current
		updateMethodLookupCacheForSelector: aSelector asSymbol
		method: ((aBehavior persistentMethodDictForEnv: 0) at: targetSelector asSymbol)
		in: aBehavior
]

{ #category : 'private' }
RwTransientMethodAliasTest >> _loadAliasProjectNamed: projectName [
	"a class AliasTarget with #answer, in category 'accessing', and #aliasTarget, in category
		'other'"

	^ self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName |
			| classDef |
			theResolvedProject
				addPackagesNamed: {(projectName , '-Core')}
				toComponentNamed: componentName.
			classDef := RwClassDefinition
				newForClassNamed: 'AliasTarget'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			classDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'answer ^1' protocol: 'accessing');
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'aliasTarget ^2' protocol: 'other').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: classDef ]
]

{ #category : 'private' }
RwTransientMethodAliasTest >> _loadProjectNamed: projectName configuredBy: aBlock [
	"load a project built by aBlock; answer the resolved project"

	| componentName resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	componentName := 'Core'.
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName1;
		addLoadComponentNamed: componentName;
		yourself.
	aBlock value: resolvedProject value: componentName.
	resolvedProject
		resolveProject;
		load.
	^ resolvedProject
]

{ #category : 'running' }
RwTransientMethodAliasTest >> tearDown [
	aliased == true
		ifTrue: [
			"rebuild the transient method dictionaries from the session-method packages, which
				drops the simulated alias"
			GsPackagePolicy current refreshSessionMethodDictionary ].
	super tearDown
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testLookupAnswersNotFoundForAnAliasAlone [
	"an alias for a selector the class has no method for is not a method of that selector"

	| projectName targetClass |
	projectName := 'AliasLookupAlone'.
	self _loadAliasProjectNamed: projectName.
	[
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'aliasOnly' to: #'aliasTarget' in: targetClass.
	self
		assert: (targetClass compiledMethodAt: #'aliasOnly' otherwise: nil) selector
		equals: #'aliasTarget'.
	self
		assert:
			(targetClass rwCompiledMethodAt: #'aliasOnly' environmentId: 0 otherwise: #'none')
		equals: #'none' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testLookupAnswersPersistentMethodForAnAlias [
	"a transient entry whose method has another selector is an alias: the method of the selector is
		the persistent one"

	| projectName targetClass |
	projectName := 'AliasLookupPersistent'.
	self _loadAliasProjectNamed: projectName.
	[
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	self
		assert: (targetClass compiledMethodAt: #'answer' otherwise: nil) selector
		equals: #'aliasTarget'.
	self
		assert: (targetClass rwCompiledMethodAt: #'answer' environmentId: 0 otherwise: nil)
		identical: ((targetClass persistentMethodDictForEnv: 0) at: #'answer') ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testLookupAnswersSessionMethod [
	"a transient entry whose method has the selector asked for is a session method, and shadows the
		persistent method"

	| projectName targetClass sessionMethod |
	projectName := 'AliasLookupSession'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName |
			| classDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Session')}
					toComponentNamed: componentName;
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: projectName , '-Session'.
			classDef := RwClassDefinition
				newForClassNamed: 'AliasSessionTarget'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			classDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'answer ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: classDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'AliasSessionTarget'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'answer ^3'
						protocol: '*' , (projectName , '-Session') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Session')
				addClassExtensionDefinition: extensionDef ].
	[
	targetClass := Rowan globalNamed: 'AliasSessionTarget'.
	sessionMethod := (targetClass transientMethodDictForEnv: 0) at: #'answer'.
	self
		assert: sessionMethod sourceString equals: 'answer ^3';
		assert: (targetClass rwCompiledMethodAt: #'answer' environmentId: 0 otherwise: nil)
			identical: sessionMethod ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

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

	self
		_alias: aSelector
		toMethod: ((aBehavior persistentMethodDictForEnv: 0) at: targetSelector asSymbol)
		in: aBehavior
]

{ #category : 'private' }
RwTransientMethodAliasTest >> _alias: aSelector toMethod: aMethod in: aBehavior [
	"make the session's transient method dictionary of aBehavior map aSelector to aMethod"

	aliased := true.
	GsPackagePolicy current
		updateMethodLookupCacheForSelector: aSelector asSymbol
		method: aMethod
		in: aBehavior
]

{ #category : 'private' }
RwTransientMethodAliasTest >> _auditDetailsOf: projectName [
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
RwTransientMethodAliasTest >> _foreignMethod [
	"a method of an unpackaged class, AliasForeign, which tearDown removes"

	| foreignClass |
	foreignClass := Object
		subclass: 'AliasForeign'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: UserGlobals.
	foreignClass
		compileMethod: 'foreign ^0'
		dictionaries: System myUserProfile symbolList
		category: 'other'
		environmentId: 0.
	^ foreignClass compiledMethodAt: #'foreign'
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
	UserGlobals removeKey: #'AliasForeign' ifAbsent: [  ].
	aliased == true
		ifTrue: [
			"rebuild the transient method dictionaries from the session-method packages, which
				drops the simulated alias"
			GsPackagePolicy current refreshSessionMethodDictionary ].
	super tearDown
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testAdoptClassMethodsIgnoresAnAlias [
	"adopting a class's methods adopts the method of each selector, not an alias for it"

	| projectName targetClass answer aliasTarget |
	projectName := 'AliasAdoptClass'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	answer := (targetClass persistentMethodDictForEnv: 0) at: #'answer'.
	aliasTarget := (targetClass persistentMethodDictForEnv: 0) at: #'aliasTarget'.
	Rowan packageTools disown disownClassNamed: 'AliasTarget'.
	self deny: answer isFromRowan.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	Rowan packageTools adopt
		adoptClassNamed: 'AliasTarget'
		instanceSelectors: #(#'answer' #'aliasTarget')
		classSelectors: #()
		intoPackageNamed: projectName , '-Core'.
	self
		assert: answer isFromRowan;
		assert: answer origin name asString equals: 'answer';
		assert: answer origin methodCategory asString equals: 'accessing';
		assert: aliasTarget origin name asString equals: 'aliasTarget';
		assert: aliasTarget origin methodCategory asString equals: 'other' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testAdoptMethodIgnoresAnAlias [
	"adopting a method adopts the method of the selector, not an alias for it"

	| projectName targetClass answer aliasTarget aliasTargetLoadedMethod |
	projectName := 'AliasAdoptMethod'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	answer := (targetClass persistentMethodDictForEnv: 0) at: #'answer'.
	aliasTarget := (targetClass persistentMethodDictForEnv: 0) at: #'aliasTarget'.
	aliasTargetLoadedMethod := aliasTarget origin.
	Rowan packageTools disown
		disownMethod: #'answer'
		inClassNamed: 'AliasTarget'
		isMeta: false.
	self deny: answer isFromRowan.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	Rowan packageTools adopt
		adoptMethod: #'answer'
		inClassNamed: 'AliasTarget'
		isMeta: false
		intoPackageNamed: projectName , '-Core'.
	self
		assert: answer isFromRowan;
		assert: answer origin name asString equals: 'answer';
		assert: aliasTarget origin identical: aliasTargetLoadedMethod ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testAuditIgnoresAnAlias [
	"the audit checks a loaded method against the method of its selector, not against an alias"

	| projectName targetClass |
	projectName := 'AliasAudit'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testAuditOfCategoriesIgnoresAnAlias [
	"the audit of a packaged class's categories finds the loaded method of each selector's method,
		not of an alias -- here a method of an unpackaged class"

	| projectName targetClass |
	projectName := 'AliasAuditCategories'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' toMethod: self _foreignMethod in: targetClass.
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testCompileKeepsThePackageOfTheSelectorsMethod [
	"compiling a method of a packaged class keeps it in the package of the method it replaces, not
		of an alias for it -- here a method of an unpackaged class"

	| projectName targetClass answer |
	projectName := 'AliasCompile'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' toMethod: self _foreignMethod in: targetClass.
	targetClass
		compileMethod: 'answer ^11'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 0.
	answer := (targetClass persistentMethodDictForEnv: 0) at: #'answer'.
	self
		assert: answer sourceString equals: 'answer ^11';
		assert: answer isFromRowan;
		assert: answer rowanPackageName equals: projectName , '-Core' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testDisownMethodIgnoresAnAlias [
	"disowning a method disowns the method of the selector, not an alias for it"

	| projectName targetClass answer aliasTarget aliasTargetLoadedMethod |
	projectName := 'AliasDisown'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	answer := (targetClass persistentMethodDictForEnv: 0) at: #'answer'.
	aliasTarget := (targetClass persistentMethodDictForEnv: 0) at: #'aliasTarget'.
	aliasTargetLoadedMethod := aliasTarget origin.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	Rowan packageTools disown
		disownMethod: #'answer'
		inClassNamed: 'AliasTarget'
		isMeta: false.
	self
		deny: answer isFromRowan;
		assert: aliasTarget origin identical: aliasTargetLoadedMethod ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testImageLoadedMethodIgnoresAnAlias [
	"Rowan image answers the loaded method of the selector's method, not of an alias for it"

	| projectName targetClass answer |
	projectName := 'AliasImage'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	answer := (targetClass persistentMethodDictForEnv: 0) at: #'answer'.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	self
		assert:
			(Rowan image
				loadedMethod: #'answer'
				inClassNamed: 'AliasTarget'
				isMeta: false
				environmentId: 0
				ifFound: [ :loadedMethod | loadedMethod handle ]
				ifAbsent: [  ])
		identical: answer ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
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

{ #category : 'tests' }
RwTransientMethodAliasTest >> testRegistryDeleteMethodDeletesTheSelectorsMethod [
	"deleting a method from the registry deletes the method of the selector, not an alias for it"

	| projectName targetClass registry |
	projectName := 'AliasRegistryDelete'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' to: #'aliasTarget' in: targetClass.
	registry := (Rowan image symbolDictNamed: self _symbolDictionaryName1)
		rowanSymbolDictionaryRegistry.
	registry
		deleteMethod: #'answer'
		for: targetClass
		implementationClass: RwGsSymbolDictionaryRegistry_ImplementationV2.
	self
		deny: ((targetClass persistentMethodDictForEnv: 0) includesKey: #'answer');
		assert: ((targetClass persistentMethodDictForEnv: 0) includesKey: #'aliasTarget') ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwTransientMethodAliasTest >> testRemoveSelectorRemovesTheSelectorsMethodThroughRowan [
	"removing a packaged method removes it through Rowan, as the method of the selector is packaged,
		though an alias for it is not"

	| projectName targetClass |
	projectName := 'AliasRemoveSelector'.
	self _loadAliasProjectNamed: projectName.
	[ 
	targetClass := Rowan globalNamed: 'AliasTarget'.
	self _alias: #'answer' toMethod: self _foreignMethod in: targetClass.
	targetClass removeSelector: #'answer' environmentId: 0.
	self
		deny: ((targetClass persistentMethodDictForEnv: 0) includesKey: #'answer');
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

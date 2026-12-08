Class {
	#name : 'RwMethodEnvironmentTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwMethodEnvironmentTest >> _addInstanceMethodSource: sourceString ofClassNamed: className to: packageName in: resolvedProject [
	"add the instance method sourceString to the extension of the class named className in the
		package named packageName of resolvedProject, making the extension if there is none"

	| package |
	package := resolvedProject packageNamed: packageName.
	(package classExtensions includesKey: className)
		ifFalse: [ package addClassExtensionDefinition: (RwClassExtensionDefinition newForClassNamed: className) ].
	(package classExtensions at: className)
		addInstanceMethodDefinition:
			(RwMethodDefinition newForSource: sourceString protocol: '*' , packageName asLowercase)
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _addSessionMethod: sourceString to: aBehavior environmentId: envId [
	"compile sourceString as a session method of aBehavior in environment envId, without telling
		Rowan: into the GsPackage of the symbol dictionary of aBehavior, in category 'probing', and
		active in this session; answer the method"

	| methodDict categoryDict method gsPackage dicts |
	Rowan image ensureSessionMethodsEnabled.
	methodDict := GsMethodDictionary new.
	categoryDict := GsMethodDictionary new.
	method := aBehavior
		compileMethod: sourceString
		dictionaries: System myUserProfile symbolList
		category: #'probing'
		intoMethodDict: methodDict
		intoCategories: categoryDict
		environmentId: envId.
	gsPackage := self _sessionMethodPackageOf: aBehavior.
	dicts := (GsPackage canUnderstand: #'methodAndCategoryDictionaryFor:environmentId:')
		ifTrue: [ gsPackage methodAndCategoryDictionaryFor: aBehavior environmentId: envId ]
		ifFalse: [ gsPackage methodAndCategoryDictionaryFor: aBehavior ].
	(dicts at: 1) at: method selector put: method.
	((dicts at: 2) at: #'probing' ifAbsent: [ (dicts at: 2) at: #'probing' put: SymbolSet new ])
		add: method selector.
	GsPackagePolicy current refreshSessionMethodDictionary.
	^ method
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _assertAdoptClassWithSessionMethodRefusedInEnvironment: envId [
	"an unpackaged class with an instance method #one, and an instance session method #sess, both
		of environment envId, is not adopted into a package of that environment: the adoption stops
		with an error that names the session method and its GsPackage, and changes nothing"

	| projectName packageName symbolList unpackagedClass oneMethod sessMethod |
	projectName := 'AdoptClassSession' , envId printString.
	packageName := projectName , '-Core'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed: {packageName} toComponentNamed: componentName;
				gemstoneSetMethodEnv: envId forPackageNamed: packageName ].
	[ 
	symbolList := System myUserProfile symbolList.
	unpackagedClass := Object
		subclass: projectName , 'Class'
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: (Rowan globalNamed: self _symbolDictionaryName1)
		options: #().
	unpackagedClass category: packageName.
	unpackagedClass
		compileMethod: 'one ^1'
		dictionaries: symbolList
		category: 'accessing'
		environmentId: envId.
	oneMethod := unpackagedClass compiledMethodAt: #'one' environmentId: envId.
	[ 
	sessMethod := self _addSessionMethod: 'sess ^42' to: unpackagedClass environmentId: envId.
	self
		assert:
			([ 
			Rowan packageTools adopt adoptClass: unpackagedClass intoPackageNamed: packageName.
			nil ]
				on: Error
				do: [ :ex | ex return: ex messageText ])
		equals:
			'The method ' , unpackagedClass name asString printString , '>>sess of method environment '
				, envId printString , ' is a session method of the GsPackage '
				, (self _sessionMethodPackageOf: unpackagedClass) name asString printString
				, ' and cannot be adopted'.
	self
		assert: unpackagedClass rowanPackageName equals: Rowan unpackagedName;
		assert: oneMethod rowanPackageName equals: Rowan unpackagedName;
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName;
		assert: ((unpackagedClass persistentMethodDictForEnv: envId) includesKey: #'sess') not;
		assert: (unpackagedClass rwCompiledMethodAt: #'sess' environmentId: envId) identical: sessMethod;
		assert: ((Rowan image loadedPackageNamed: packageName) loadedClasses includesKey: unpackagedClass name asString) not ]
		ensure: [ self _removeSessionMethod: #'sess' from: unpackagedClass environmentId: envId ] ]
		ensure: [ 
			| symbolDictionary |
			(Rowan projectNamed: projectName) unload.
			symbolDictionary := Rowan globalNamed: self _symbolDictionaryName1.
			(symbolDictionary includesKey: (projectName , 'Class') asSymbol)
				ifTrue: [ symbolDictionary removeKey: (projectName , 'Class') asSymbol ] ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _assertAdoptSessionMethodRefusedInEnvironment: envId [
	"an unpackaged instance session method #sess, of environment envId, of a class of a package of
		that environment is not adopted, into the class's own package or into an extension package of
		that environment: the adoption stops with an error that names the session method and its
		GsPackage, and changes nothing"

	| projectName targetClass className sessMethod expectedError auditMessages |
	projectName := 'AdoptSession' , envId printString.
	self _loadMoveProjectNamed: projectName methodEnv: envId sessionMethods: false.
	[ 
	targetClass := Rowan globalNamed: projectName , 'Target'.
	className := targetClass name asString.
	[ 
	sessMethod := self _addSessionMethod: 'sess ^42' to: targetClass environmentId: envId.
	expectedError := 'The method ' , className printString , '>>sess of method environment '
		, envId printString , ' is a session method of the GsPackage '
		, (self _sessionMethodPackageOf: targetClass) name asString printString
		, ' and cannot be adopted'.
	auditMessages := ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray.
	self assert: auditMessages equals: {('Missing loaded method: ' , className , '>>sess')}.
	#('-E1' '-A')
		do: [ :suffix | 
			self
				assert:
					([ 
					Rowan packageTools adopt
						adoptMethod: #'sess'
						inClassNamed: className
						isMeta: false
						environmentId: envId
						intoPackageNamed: projectName , suffix.
					nil ]
						on: Error
						do: [ :ex | ex return: ex messageText ])
				equals: expectedError.
			self
				assert:
					((self
						_loadedSelectorsOf: projectName
						package: projectName , suffix
						class: className
						isMeta: false) includes: 'sess') not ].
	self
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName;
		assert: ((targetClass persistentMethodDictForEnv: envId) includesKey: #'sess') not;
		assert: (targetClass rwCompiledMethodAt: #'sess' environmentId: envId) identical: sessMethod;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: auditMessages ]
		ensure: [ self _removeSessionMethod: #'sess' from: targetClass environmentId: envId ] ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _auditDetailsOf: projectName [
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
RwMethodEnvironmentTest >> _loadAuditProjectNamed: projectName [
	"in the Rowan package convention, whose audit checks methods, not extension categories: a class
		<projectName>Base with #one in environment 0, category 'zero', and an environment-1
		extension of it with #one and #two, category '*<projectName>-env1'; and a class
		<projectName>One whose instance and class methods #one are in environment 1, category
		'accessing'"

	^ self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef env1CoreDef extensionDef |
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Env1')}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Env1'.
			coreDef := RwClassDefinition
				newForClassNamed: projectName , 'Base'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			coreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^0' protocol: 'zero').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: coreDef.
			env1CoreDef := RwClassDefinition
				newForClassNamed: projectName , 'One'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Env1'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing');
				addClassMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: projectName , '-Env1') addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: projectName , 'Base'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'one ^1'
								protocol: '*' , (projectName , '-Env1') asLowercase);
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'two ^2'
								protocol: '*' , (projectName , '-Env1') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Env1')
				addClassExtensionDefinition: extensionDef ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadedSelectorsOf: projectName package: packageName class: className isMeta: isMeta [
	"the selectors of the loaded methods of the named class (or its extension) in the named package,
		as the loaded project's definition records them"

	| packageDefinition classDefinition |
	packageDefinition := (Rowan image loadedProjectNamed: projectName) asDefinition
		packageNamed: packageName.
	classDefinition := packageDefinition classDefinitions
		at: className
		ifAbsent: [ packageDefinition classExtensions at: className ifAbsent: [ ^ #() ] ].
	^ (isMeta
		ifTrue: [ classDefinition classMethodDefinitions ]
		ifFalse: [ classDefinition instanceMethodDefinitions ]) keys asSortedCollection asArray
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadEnv1ExtensionOfUnpackagedClassProjectNamed: projectName [
	"in the RowanHybrid convention: an unpackaged class <projectName>Class with #one in environment
		0, category 'zero', extended with #one in environment 1 by -Env1, category
		'*<projectName>-env1'; answer the class"

	| className unpackagedClass |
	className := projectName , 'Class'.
	Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	unpackagedClass := Object
		subclass: className
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: (Rowan globalNamed: self _symbolDictionaryName1)
		options: #().
	unpackagedClass compileMethod: 'one ^0' dictionaries: System myUserProfile symbolList category: 'zero' environmentId: 0.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| extensionDef |
			theResolvedProject
				packageConvention: 'RowanHybrid';
				addPackagesNamed: {(projectName , '-Env1')} toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Env1'.
			extensionDef := RwClassExtensionDefinition newForClassNamed: className.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'one ^1'
						protocol: '*' , (projectName , '-Env1') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Env1')
				addClassExtensionDefinition: extensionDef ].
	^ unpackagedClass
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadExtensionCategoryProjectNamed: projectName convention: packageConvention sessionMethods: useSessionMethods [
	"in the given package convention: a class <projectName>Base in -Core with #one in environment 0,
		category 'zero'; an environment-0 extension of it in -Ext0 with #zero; and an environment-1
		extension of it in -Env1 with the instance methods #one and #two and the class method #cone,
		each in its package's extension category; -Env1 uses session methods if useSessionMethods"

	^ self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef ext0Def env1Def |
			theResolvedProject
				packageConvention: packageConvention;
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Ext0').
					(projectName , '-Env1')}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Env1'.
			useSessionMethods
				ifTrue: [ 
					theResolvedProject
						gemstoneSetUseSessionMethodsForExtensions: true
						forPackageNamed: projectName , '-Env1' ].
			coreDef := RwClassDefinition
				newForClassNamed: projectName , 'Base'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			coreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^0' protocol: 'zero').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: coreDef.
			ext0Def := RwClassExtensionDefinition newForClassNamed: projectName , 'Base'.
			ext0Def
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'zero ^0'
						protocol: '*' , (projectName , '-Ext0') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Ext0') addClassExtensionDefinition: ext0Def.
			env1Def := RwClassExtensionDefinition newForClassNamed: projectName , 'Base'.
			env1Def
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'one ^1'
								protocol: '*' , (projectName , '-Env1') asLowercase);
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'two ^2'
								protocol: '*' , (projectName , '-Env1') asLowercase);
				addClassMethodDefinition:
						(RwMethodDefinition
								newForSource: 'cone ^1'
								protocol: '*' , (projectName , '-Env1') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Env1') addClassExtensionDefinition: env1Def ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadMoveProjectNamed: projectName methodEnv: envId sessionMethods: useSessionMethods [
	"packages -A, -B, -E1 and -E2, all with method environment envId: a class <projectName>Target
		in -A with an instance method #one and a class method #cone, and an extension of it in -E1
		with #ext; the extension packages use session methods if useSessionMethods"

	^ self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| classDef extensionDef |
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed:
					{(projectName , '-A').
					(projectName , '-B').
					(projectName , '-E1').
					(projectName , '-E2')}
					toComponentNamed: componentName.
			#('-A' '-B' '-E1' '-E2')
				do: [ :suffix | theResolvedProject gemstoneSetMethodEnv: envId forPackageNamed: projectName , suffix ].
			useSessionMethods
				ifTrue: [ 
					#('-E1' '-E2')
						do: [ :suffix | 
							theResolvedProject
								gemstoneSetUseSessionMethodsForExtensions: true
								forPackageNamed: projectName , suffix ] ].
			classDef := RwClassDefinition
				newForClassNamed: projectName , 'Target'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-A'
				comment: ''
				pools: #()
				type: 'normal'.
			classDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing');
				addClassMethodDefinition:
						(RwMethodDefinition newForSource: 'cone ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: projectName , '-A') addClassDefinition: classDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: projectName , 'Target'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'ext ^1'
						protocol: '*' , (projectName , '-E1') asLowercase).
			(theResolvedProject packageNamed: projectName , '-E1')
				addClassExtensionDefinition: extensionDef ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadProjectNamed: projectName configuredBy: aBlock [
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

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadSameSelectorProjectNamed: projectName [
	"packages -Core and -Core2 in environment 0, and -Env1 and -Env1b in environment 1: a class
		<projectName>Base in -Core with an instance method #foo, answering 0, in environment 0, and an
		extension of it in -Env1 with an instance method #foo, answering 1, in environment 1"

	^ self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName |
			| classDef |
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Core2').
					(projectName , '-Env1').
					(projectName , '-Env1b')}
					toComponentNamed: componentName.
			#('-Env1' '-Env1b')
				do: [ :suffix | theResolvedProject gemstoneSetMethodEnv: 1 forPackageNamed: projectName , suffix ].
			classDef := RwClassDefinition
				newForClassNamed: projectName , 'Base'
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
					(RwMethodDefinition newForSource: 'foo ^0' protocol: 'accessing').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: classDef.
			self
				_addInstanceMethodSource: 'foo ^1'
				ofClassNamed: projectName , 'Base'
				to: projectName , '-Env1'
				in: theResolvedProject ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _methodMovesLoading: resolvedProject [
	"load resolvedProject over its loaded version; answer the method moves that the load finds,
		each as '<package before>><package after> <selector>', sorted"

	| moves |
	moves := ((RwProjectSetDefinition new
		addDefinition: resolvedProject;
		yourself)
		compareAgainstBaseForLoader:
			(RwProjectSetDefinition new
				addDefinition: (Rowan image loadedProjectNamed: resolvedProject projectName) asDefinition;
				yourself)) movedMethods.
	resolvedProject load.
	^ (moves
		collect: [ :each |
			each packageBefore name , '>' , each packageAfter name , ' ' , each methodAfter selector ])
		asSortedCollection asArray
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _moveInstanceMethod: selector ofClassNamed: className from: fromPackageName to: toPackageName in: resolvedProject [
	"move the instance method selector of the class named className from the package named
		fromPackageName of resolvedProject to an extension in the package named toPackageName"

	self
		_addInstanceMethodSource:
			(self
				_removeInstanceMethod: selector
				ofClassNamed: className
				from: fromPackageName
				in: resolvedProject) source
		ofClassNamed: className
		to: toPackageName
		in: resolvedProject
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _moveToNewVersion: resolvedProject named: projectName [
	"in one load, move the class of _loadMoveProjectNamed:... from -A to -B with an added instance
		variable, so that it gets a new version, and its extension from -E1 to -E2"

	| classDef extensionDef |
	classDef := (resolvedProject packageNamed: projectName , '-A') classDefinitions
		at: projectName , 'Target'.
	(resolvedProject packageNamed: projectName , '-A') removeClassDefinition: classDef.
	classDef
		category: projectName , '-B';
		instVarNames: #('added').
	(resolvedProject packageNamed: projectName , '-B') addClassDefinition: classDef.
	extensionDef := (resolvedProject packageNamed: projectName , '-E1') classExtensions
		at: projectName , 'Target'.
	(resolvedProject packageNamed: projectName , '-E1')
		removeClassExtensionDefinition: extensionDef.
	extensionDef := RwClassExtensionDefinition newForClassNamed: projectName , 'Target'.
	extensionDef
		addInstanceMethodDefinition:
			(RwMethodDefinition
				newForSource: 'ext ^1'
				protocol: '*' , (projectName , '-E2') asLowercase).
	(resolvedProject packageNamed: projectName , '-E2') addClassExtensionDefinition: extensionDef.
	resolvedProject load
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _moveToNewVersionMethodEnv: envId sessionMethods: useSessionMethods [
	"load the project of _loadMoveProjectNamed:..., move its class to a new version, and check that
		the methods of the new version are in their new packages, in environment envId, and that the
		methods of the old version are no longer Rowan's: their loaded methods moved on"

	| projectName resolvedProject oldClass newClass |
	projectName := 'MoveNewVersionEnv' , envId printString
		,
			(useSessionMethods
				ifTrue: [ 'Session' ]
				ifFalse: [ '' ]).
	resolvedProject := self
		_loadMoveProjectNamed: projectName
		methodEnv: envId
		sessionMethods: useSessionMethods.
	[ 
	oldClass := Rowan globalNamed: projectName , 'Target'.
	self _moveToNewVersion: resolvedProject named: projectName.
	newClass := Rowan globalNamed: projectName , 'Target'.
	self
		deny: newClass == oldClass;
		assert: (newClass compiledMethodAt: #'one' environmentId: envId) rowanPackageName
			equals: projectName , '-B';
		assert: (newClass class compiledMethodAt: #'cone' environmentId: envId) rowanPackageName
			equals: projectName , '-B';
		assert: (newClass compiledMethodAt: #'ext' environmentId: envId) rowanPackageName
			equals: projectName , '-E2'.
	{(oldClass -> #'one').
	(oldClass class -> #'cone').
	(oldClass -> #'ext')}
		do: [ :assoc | 
			self
				deny: (assoc key compiledMethodAt: assoc value environmentId: envId) isFromRowan
				description: assoc printString , ' of the old version is still Rowan''s' ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _removeInstanceMethod: selector ofClassNamed: className from: packageName in: resolvedProject [
	"remove the instance method selector from the definition or the extension of the class named
		className in the package named packageName of resolvedProject, and an extension it leaves
		empty; answer the method definition"

	| package classDef methodDef |
	package := resolvedProject packageNamed: packageName.
	classDef := package classDefinitions
		at: className
		ifAbsent: [ package classExtensions at: className ].
	methodDef := classDef removeInstanceMethod: selector.
	(classDef isClassExtension and: [ classDef isEmpty ])
		ifTrue: [ package removeClassExtensionDefinition: classDef ].
	^ methodDef
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _removeSessionMethod: aSelector from: aBehavior environmentId: envId [
	"remove the session method of aSelector of environment envId that _addSessionMethod:to:environmentId:
		gave aBehavior"

	| gsPackage |
	gsPackage := self _sessionMethodPackageOf: aBehavior.
	(GsPackage canUnderstand: #'removeMethodAt:for:environmentId:')
		ifTrue: [ gsPackage removeMethodAt: aSelector for: aBehavior environmentId: envId ]
		ifFalse: [ gsPackage removeMethodAt: aSelector for: aBehavior ].
	GsPackagePolicy current refreshSessionMethodDictionary
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _sessionMethodPackageOf: aBehavior [
	"the GsPackage of the symbol dictionary of aBehavior, which holds the session methods of
		_addSessionMethod:to:environmentId:"

	| symbolDictionary |
	symbolDictionary := (System myUserProfile symbolList
		dictionaryAndSymbolOf: aBehavior theNonMetaClass) first.
	^ (symbolDictionary at: GsPackage globalName otherwise: nil)
		ifNil: [ GsPackage installIn: symbolDictionary ]
]

{ #category : 'private' }
RwMethodEnvironmentTest >> _sessionMethodsSupportEnvironments [
	"session methods outside environment 0 need kernel support added in GemStone 4.0"

	^ GsPackage canUnderstand: #'methodAndCategoryDictionaryFor:environmentId:'
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptClassIntoEnv1Package [
	"unpackaged classes whose instance and class methods #one are in environment 1 are adopted, with
		those methods in their own categories, into an environment-1 package: one by
		adoptClass:intoPackageNamed:, which adopts all of its methods, and one by
		adoptClassNamed:instanceSelectors:classSelectors:intoPackageNamed:"

	| projectName packageName symbolList classes |
	projectName := 'AdoptClassEnv1'.
	packageName := projectName , '-Env1'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed: {packageName} toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: packageName ].
	[ 
	symbolList := System myUserProfile symbolList.
	classes := #('One' 'Two')
		collect: [ :suffix | 
			| unpackagedClass |
			unpackagedClass := Object
				subclass: projectName , suffix
				instVarNames: #()
				classVars: #()
				classInstVars: #()
				poolDictionaries: #()
				inDictionary: (Rowan globalNamed: self _symbolDictionaryName1)
				options: #().
			unpackagedClass category: packageName.
			{unpackagedClass.
			(unpackagedClass class)}
				do: [ :aBehavior | 
					aBehavior
						compileMethod: 'one ^1'
						dictionaries: symbolList
						category: 'accessing'
						environmentId: 1 ].
			unpackagedClass ].
	Rowan packageTools adopt adoptClass: classes first intoPackageNamed: packageName.
	Rowan packageTools adopt
		adoptClassNamed: classes last name asString
		instanceSelectors: #(#'one')
		classSelectors: #(#'one')
		intoPackageNamed: packageName.
	classes
		do: [ :aClass | 
			self assert: aClass rowanPackageName equals: packageName.
			{aClass.
			(aClass class)}
				do: [ :aBehavior | 
					| env1Method |
					env1Method := aBehavior compiledMethodAt: #'one' environmentId: 1.
					self
						assert: env1Method rowanPackageName equals: packageName;
						assert: env1Method origin handle identical: env1Method;
						assert: env1Method origin methodCategory equals: 'accessing' ] ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptClassWithSessionMethodEnv0Error [
	"an unpackaged class with an environment-0 session method is not adopted into an
		environment-0 package"

	self _assertAdoptClassWithSessionMethodRefusedInEnvironment: 0
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptClassWithSessionMethodEnv1Error [
	"an unpackaged class with an environment-1 session method is not adopted into an
		environment-1 package"

	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	self _assertAdoptClassWithSessionMethodRefusedInEnvironment: 1
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptEnv1ExtensionMethod [
	"an unpackaged environment-1 method of a class of an environment-0 package is adopted, in its own
		category, into the environment-1 package that extends the class; the environment-0 method of
		the same selector, of another package, keeps its loaded method"

	| projectName baseClass env0Method env1Method env0LoadedMethod category |
	projectName := 'AdoptEnv1Extension'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	env0Method := baseClass compiledMethodAt: #'one' environmentId: 0.
	env1Method := baseClass compiledMethodAt: #'one' environmentId: 1.
	env0LoadedMethod := env0Method origin.
	category := baseClass categoryOfSelector: #'one' environmentId: 1.
	((Rowan image loadedPackageNamed: projectName , '-Env1')
		classOrExtensionForClassNamed: baseClass name asString
		ifAbsent: [  ]) loadedInstanceMethods removeKey: 'one'.
	env1Method _origin: nil.
	Rowan packageTools adopt
		adoptMethod: #'one'
		inClassNamed: baseClass name asString
		isMeta: false
		environmentId: 1
		intoPackageNamed: projectName , '-Env1'.
	self
		assert: env1Method rowanPackageName equals: projectName , '-Env1';
		assert: env1Method origin handle identical: env1Method;
		assert: env1Method origin methodCategory equals: category asString;
		assert: env0Method origin identical: env0LoadedMethod;
		assert: env0LoadedMethod handle identical: env0Method;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptEnv1Method [
	"unpackaged environment-1 instance and class methods of a class of an environment-1 package are
		adopted, in their own categories, into that package"

	| projectName env1Class loadedClass |
	projectName := 'AdoptEnv1Method'.
	self _loadAuditProjectNamed: projectName.
	[ 
	env1Class := Rowan globalNamed: projectName , 'One'.
	loadedClass := Rowan image loadedClassForClass: env1Class ifAbsent: [  ].
	loadedClass loadedInstanceMethods removeKey: 'one'.
	loadedClass loadedClassMethods removeKey: 'one'.
	{env1Class.
	(env1Class class)}
		do: [ :aBehavior | 
			(aBehavior compiledMethodAt: #'one' environmentId: 1) _origin: nil.
			Rowan packageTools adopt
				adoptMethod: #'one'
				inClassNamed: env1Class name asString
				isMeta: aBehavior isMeta
				environmentId: 1
				intoPackageNamed: projectName , '-Env1' ].
	{env1Class.
	(env1Class class)}
		do: [ :aBehavior | 
			| env1Method |
			env1Method := aBehavior compiledMethodAt: #'one' environmentId: 1.
			self
				assert: env1Method rowanPackageName equals: projectName , '-Env1';
				assert: env1Method origin handle identical: env1Method;
				assert: env1Method origin methodCategory equals: 'accessing' ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptIntoPackageOfAnotherEnvironmentError [
	"an unpackaged method is not adopted into a package of another method environment: the
		environment-1 method into the environment-0 package, nor the environment-0 method into the
		environment-1 package; each stays unpackaged, and is then adopted into the package of its own
		environment"

	| projectName baseClass className env0Method env1Method errorTextOf |
	projectName := 'AdoptOtherEnvError'.
	self _loadAuditProjectNamed: projectName.
	errorTextOf := [ :aBlock | 
	aBlock
		on: Error
		do: [ :ex | ex return: ex messageText ] ].
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	className := baseClass name asString.
	env0Method := baseClass compiledMethodAt: #'one' environmentId: 0.
	env1Method := baseClass compiledMethodAt: #'one' environmentId: 1.
	((Rowan image loadedPackageNamed: projectName , '-Core')
		classOrExtensionForClassNamed: className
		ifAbsent: [  ]) loadedInstanceMethods removeKey: 'one'.
	env0Method _origin: nil.
	((Rowan image loadedPackageNamed: projectName , '-Env1')
		classOrExtensionForClassNamed: className
		ifAbsent: [  ]) loadedInstanceMethods removeKey: 'one'.
	env1Method _origin: nil.
	self
		assert:
			(errorTextOf
				value: [ 
					Rowan packageTools adopt
						adoptMethod: #'one'
						inClassNamed: className
						isMeta: false
						environmentId: 1
						intoPackageNamed: projectName , '-Core' ])
		equals:
			'The method ' , className printString
				, '>>one of method environment 1 cannot be adopted into the package '
				, (projectName , '-Core') printString , ' of method environment 0'.
	self
		assert:
			(errorTextOf
				value: [ 
					Rowan packageTools adopt
						adoptMethod: #'one'
						inClassNamed: className
						isMeta: false
						intoPackageNamed: projectName , '-Env1' ])
		equals:
			'The method ' , className printString
				, '>>one of method environment 0 cannot be adopted into the package '
				, (projectName , '-Env1') printString , ' of method environment 1'.
	self
		assert: env0Method rowanPackageName equals: Rowan unpackagedName;
		assert: env1Method rowanPackageName equals: Rowan unpackagedName.
	Rowan packageTools adopt
		adoptMethod: #'one'
		inClassNamed: className
		isMeta: false
		intoPackageNamed: projectName , '-Core'.
	Rowan packageTools adopt
		adoptMethod: #'one'
		inClassNamed: className
		isMeta: false
		environmentId: 1
		intoPackageNamed: projectName , '-Env1'.
	self
		assert: env0Method rowanPackageName equals: projectName , '-Core';
		assert: env1Method rowanPackageName equals: projectName , '-Env1';
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptSessionMethodEnv0Error [
	"an unpackaged environment-0 session method is not adopted"

	self _assertAdoptSessionMethodRefusedInEnvironment: 0
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptSessionMethodEnv1Error [
	"an unpackaged environment-1 session method is not adopted"

	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	self _assertAdoptSessionMethodRefusedInEnvironment: 1
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAdoptSymbolDictionaryWithSessionMethodError [
	"the unpackaged classes of a symbol dictionary, the last of which to be adopted has an
		environment-0 session method, are not adopted: the adoption stops, before it adopts any
		class, with an error that names the session method"

	| projectName packageName symbolDictionary symbolList classes sessClass |
	projectName := 'AdoptSymDictSession'.
	packageName := projectName , '-Core'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			theResolvedProject
				packageConvention: 'Rowan';
				gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName2;
				addPackagesNamed: {packageName} toComponentNamed: componentName ].
	symbolDictionary := Rowan globalNamed: self _symbolDictionaryName2.
	symbolList := System myUserProfile symbolList.
	classes := #('A' 'B' 'C' 'D' 'E')
		collect: [ :suffix | 
			| unpackagedClass |
			unpackagedClass := Object
				subclass: projectName , suffix
				instVarNames: #()
				classVars: #()
				classInstVars: #()
				poolDictionaries: #()
				inDictionary: symbolDictionary
				options: #().
			unpackagedClass category: packageName.
			unpackagedClass
				compileMethod: 'one ^1'
				dictionaries: symbolList
				category: 'accessing'
				environmentId: 0.
			unpackagedClass ].
	"the session method is in the class the adoption would come to last"
	symbolDictionary
		keysAndValuesDo: [ :aKey :aValue | 
			(classes includesIdentical: aValue)
				ifTrue: [ sessClass := aValue ] ].
	[ 
	[ 
	self _addSessionMethod: 'sess ^42' to: sessClass environmentId: 0.
	self
		assert:
			([ 
			Rowan packageTools adopt
				adoptSymbolDictionaryNamed: self _symbolDictionaryName2
				intoPackageNamed: packageName.
			nil ]
				on: Error
				do: [ :ex | ex return: ex messageText ])
		equals:
			'The method ' , sessClass name asString printString
				, '>>sess of method environment 0 is a session method of the GsPackage '
				, (self _sessionMethodPackageOf: sessClass) name asString printString
				, ' and cannot be adopted'.
	classes
		do: [ :aClass | 
			self
				assert: aClass rowanPackageName equals: Rowan unpackagedName;
				assert: (aClass compiledMethodAt: #'one' environmentId: 0) rowanPackageName
					equals: Rowan unpackagedName ] ]
		ensure: [ self _removeSessionMethod: #'sess' from: sessClass environmentId: 0 ] ]
		ensure: [ 
			(Rowan projectNamed: projectName) unload.
			classes
				do: [ :aClass | 
					(symbolDictionary includesKey: aClass name)
						ifTrue: [ symbolDictionary removeKey: aClass name ] ] ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv0ExtensionCategoryMissing [
	"an environment-0 extension whose extension category is gone is still reported as missing that
		category, in the RowanHybrid and Monticello conventions"

	#('RowanHybrid' 'Monticello')
		do: [ :packageConvention | 
			| projectName baseClass details |
			projectName := 'AuditExt0Missing' , packageConvention.
			self
				_loadExtensionCategoryProjectNamed: projectName
				convention: packageConvention
				sessionMethods: false.
			[ 
			baseClass := Rowan globalNamed: projectName , 'Base'.
			baseClass
				addCategory: 'moved' environmentId: 0;
				moveMethod: #'zero' toCategory: 'moved' environmentId: 0;
				removeCategory: '*' , (projectName , '-Ext0') asLowercase environmentId: 0.
			details := (self _auditDetailsOf: projectName)
				select: [ :each | 
					each reason == #'missingExtensionCategory'
						and: [ each category = ('*' , (projectName , '-Ext0') asLowercase) ] ].
			self
				assert: details size equals: 1;
				assert: details first behavior identical: baseClass ]
				ensure: [ (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionCategoryMissing [
	"an environment-1 extension whose instance-side extension category is gone from environment 1 is
		reported as missing that category, and only on the instance side"

	| projectName baseClass details |
	projectName := 'AuditExt1Missing'.
	self
		_loadExtensionCategoryProjectNamed: projectName
		convention: 'RowanHybrid'
		sessionMethods: false.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass addCategory: 'moved' environmentId: 1.
	#(#'one' #'two')
		do: [ :selector | baseClass moveMethod: selector toCategory: 'moved' environmentId: 1 ].
	baseClass removeCategory: '*' , (projectName , '-Env1') asLowercase environmentId: 1.
	details := (self _auditDetailsOf: projectName)
		select: [ :each | 
			each reason == #'missingExtensionCategory'
				and: [ each category = ('*' , (projectName , '-Env1') asLowercase) ] ].
	self
		assert: (details collect: [ :each | each behavior ]) asArray
		equals: {baseClass} ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionCategoryMonticello [
	"in the Monticello convention, the extension category of an environment-1 extension is found in
		environment 1: the project audits clean"

	| projectName |
	projectName := 'AuditExt1Monticello'.
	self
		_loadExtensionCategoryProjectNamed: projectName
		convention: 'Monticello'
		sessionMethods: false.
	[ 
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionCategoryRowanHybrid [
	"in the RowanHybrid convention, the extension category of an environment-1 extension is found in
		environment 1: the project audits clean"

	| projectName |
	projectName := 'AuditExt1Hybrid'.
	self
		_loadExtensionCategoryProjectNamed: projectName
		convention: 'RowanHybrid'
		sessionMethods: false.
	[ 
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionCategorySessionMethods [
	"the extension category of an environment-1 session-method extension is found among the
		session-method categories of environment 1, in the RowanHybrid and Monticello conventions"

	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	#('RowanHybrid' 'Monticello')
		do: [ :packageConvention | 
			| projectName |
			projectName := 'AuditExt1Session' , packageConvention.
			self
				_loadExtensionCategoryProjectNamed: projectName
				convention: packageConvention
				sessionMethods: true.
			[ 
			self
				assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
				equals: #() ]
				ensure: [ (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionOfUnpackagedClass [
	"an environment-1 RowanHybrid extension of an unpackaged class: the selectors of its extension
		category are audited in environment 1, so an unpackaged environment-0 method of the same
		selector is not reported as missing its loaded method"

	| projectName unpackagedClass |
	projectName := 'AuditExt1Unpackaged'.
	unpackagedClass := self _loadEnv1ExtensionOfUnpackagedClassProjectNamed: projectName.
	[ 
	self
		assert: (unpackagedClass compiledMethodAt: #'one' environmentId: 0) rowanPackageName
			equals: Rowan unpackagedName;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1ExtensionOfUnpackagedClassEmptied [
	"an environment-1 RowanHybrid extension of an unpackaged class whose loaded methods are all gone
		is still audited in environment 1, its package's environment: its environment-1 method is
		reported as missing its loaded method"

	| projectName unpackagedClass env1Method details |
	projectName := 'AuditExt1UnpackagedEmptied'.
	unpackagedClass := self _loadEnv1ExtensionOfUnpackagedClassProjectNamed: projectName.
	[ 
	env1Method := unpackagedClass compiledMethodAt: #'one' environmentId: 1.
	((Rowan image loadedPackageNamed: projectName , '-Env1')
		classOrExtensionForClassNamed: unpackagedClass name asString
		ifAbsent: [  ]) loadedInstanceMethods removeKey: 'one'.
	env1Method _origin: nil.
	details := self _auditDetailsOf: projectName.
	self
		assert: (details collect: [ :each | each reason ]) asArray
			equals: #(#'missingLoadedMethod');
		assert: details first method identical: env1Method ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1MethodCategory [
	"the audit reads the category of an environment-1 method in environment 1"

	| projectName env1Class details |
	projectName := 'AuditEnvCategory'.
	self _loadAuditProjectNamed: projectName.
	[ 
	env1Class := Rowan globalNamed: projectName , 'One'.
	env1Class
		addCategory: 'moved' environmentId: 1;
		moveMethod: #'one' toCategory: 'moved' environmentId: 1.
	details := self _auditDetailsOf: projectName.
	self
		assert: (details collect: [ :each | each reason ]) asArray
			equals: #(#'differentMethodCategory');
		assert: details first behavior identical: env1Class;
		assert: details first loadedCategory equals: #'moved' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1MethodMissing [
	"an environment-1 method that is gone is reported missing, though environment 0 has a method of
		the same selector"

	| projectName baseClass details |
	projectName := 'AuditEnvMissing'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	"gone as an engine upgrade leaves it: removed without telling Rowan"
	baseClass _removeUnPackagedSelector: #'one' environmentId: 1.
	self assert: (baseClass compiledMethodAt: #'one' environmentId: 0 otherwise: nil) notNil.
	details := self _auditDetailsOf: projectName.
	self
		assert: (details collect: [ :each | each reason ]) asArray
			equals: #(#'missingCompiledMethod');
		assert: details first behavior identical: baseClass;
		assert: details first loadedMethod handle environmentId equals: 1 ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1MethodsPresent [
	"the environment-1 methods of a class and of its metaclass audit clean"

	| projectName env1Class |
	projectName := 'AuditEnvPresent'.
	self _loadAuditProjectNamed: projectName.
	[ 
	env1Class := Rowan globalNamed: projectName , 'One'.
	self
		assert:
			(((self _auditDetailsOf: projectName)
				select: [ :each | each behavior == env1Class or: [ each behavior == env1Class class ] ])
				collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1MethodUnpackaged [
	"an environment-1 instance method and class method of a class of an environment-1 package, added
		without telling Rowan, are reported as missing their loaded methods"

	| projectName env1Class details |
	projectName := 'AuditEnvUnpackaged'.
	self _loadAuditProjectNamed: projectName.
	[ 
	env1Class := Rowan globalNamed: projectName , 'One'.
	env1Class
		compileMethod: 'three ^3'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 1.
	env1Class class
		compileMethod: 'cthree ^3'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 1.
	details := self _auditDetailsOf: projectName.
	self
		assert: (details collect: [ :each | each reason ]) asArray
			equals: #(#'missingLoadedMethod' #'missingLoadedMethod');
		assert: (details collect: [ :each | each method ]) asArray
			equals:
				{(env1Class compiledMethodAt: #'three' environmentId: 1).
					(env1Class class compiledMethodAt: #'cthree' environmentId: 1)} ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnv1SessionMethodPresent [
	"an environment-1 session method audits clean: found in environment 1, with its category"

	| projectName |
	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	projectName := 'AuditEnvSession'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef extensionDef |
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Session')}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Session';
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: projectName , '-Session'.
			coreDef := RwClassDefinition
				newForClassNamed: projectName , 'Base'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			coreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^0' protocol: 'zero').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: coreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: projectName , 'Base'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'one ^1'
								protocol: '*' , (projectName , '-Session') asLowercase);
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'sessionOne ^1'
								protocol: '*' , (projectName , '-Session') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Session')
				addClassExtensionDefinition: extensionDef ].
	[ 
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditEnvNMethodOfEnv0ClassUnpackaged [
	"an environment-1 instance method and an environment-2 class method of a class of an
		environment-0 package, added without telling Rowan, are reported as missing their loaded
		methods; the packaged environment-1 methods of the class's extension are not"

	| projectName baseClass details |
	projectName := 'AuditEnvNOfEnv0Class'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass
		compileMethod: 'three ^3'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 1.
	baseClass class
		compileMethod: 'cthree ^3'
		dictionaries: System myUserProfile symbolList
		category: 'accessing'
		environmentId: 2.
	details := self _auditDetailsOf: projectName.
	self
		assert: (details collect: [ :each | each reason ]) asArray
			equals: #(#'missingLoadedMethod' #'missingLoadedMethod');
		assert: (details collect: [ :each | each method ]) asArray
			equals:
				{(baseClass compiledMethodAt: #'three' environmentId: 1).
					(baseClass class compiledMethodAt: #'cthree' environmentId: 2)} ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testAuditSameSelectorInBothEnvironments [
	"a selector with a method in environment 0 and another, of another category, in environment 1:
		each loaded method is audited against the method of its own environment"

	| projectName baseClass |
	projectName := 'AuditEnvBoth'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	self
		deny:
			(baseClass compiledMethodAt: #'one' environmentId: 0)
				== (baseClass compiledMethodAt: #'one' environmentId: 1).
	self
		assert:
			(((self _auditDetailsOf: projectName) select: [ :each | each behavior == baseClass ])
				collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testCategoryOfSelectorInAnotherEnvironmentWithSessionMethodPackage [
	"a selector that environment 1 does not have has no category there, though a session-method
		package exists; the session-method packages are read for environment 1 only on a kernel that
		has session methods outside environment 0"

	| projectName targetClass |
	projectName := 'CategoryOtherEnvSession'.
	self _loadMoveProjectNamed: projectName methodEnv: 0 sessionMethods: true.
	[ 
	targetClass := Rowan globalNamed: projectName , 'Target'.
	self
		assert: (targetClass rwCategoryOfSelector: #'ext' environmentId: 0)
			equals: ('*' , (projectName , '-E1') asLowercase) asSymbol;
		assert: (targetClass rwCategoryOfSelector: #'ext' environmentId: 1) isNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testDisownEnv1ExtensionMethod [
	"an environment-1 extension method of a class of an environment-0 package is disowned in its own
		environment: it becomes unpackaged, the extension keeps its other method, and the
		environment-0 method of the same selector, of another package, keeps its loaded method; the
		selector without an environment still disowns the environment-0 method"

	| projectName baseClass env0Method env1Method env0LoadedMethod env1LoadedMethod |
	projectName := 'DisownEnv1Extension'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	env0Method := baseClass compiledMethodAt: #'one' environmentId: 0.
	env1Method := baseClass compiledMethodAt: #'one' environmentId: 1.
	env0LoadedMethod := env0Method origin.
	env1LoadedMethod := env1Method origin.
	Rowan packageTools disown
		disownMethod: #'one'
		inClassNamed: baseClass name asString
		isMeta: false
		environmentId: 1.
	self
		assert: env1Method rowanPackageName equals: Rowan unpackagedName;
		assert: env1Method _origin isNil;
		assert: env0Method origin identical: env0LoadedMethod;
		assert: env0Method rowanPackageName equals: projectName , '-Core';
		assert:
				(self
						_loadedSelectorsOf: projectName
						package: projectName , '-Env1'
						class: baseClass name asString
						isMeta: false)
			equals: #(#'two').
	Rowan packageTools disown
		disownMethod: #'one'
		inClassNamed: baseClass name asString
		isMeta: false.
	self
		assert: env0Method rowanPackageName equals: Rowan unpackagedName;
		assert: env1Method rowanPackageName equals: Rowan unpackagedName.
	Rowan packageTools adopt
		adoptMethod: #'one'
		inClassNamed: baseClass name asString
		isMeta: false
		environmentId: 1
		intoPackageNamed: projectName , '-Env1'.
	Rowan packageTools adopt
		adoptMethod: #'one'
		inClassNamed: baseClass name asString
		isMeta: false
		intoPackageNamed: projectName , '-Core'.
	self
		assert: env1Method rowanPackageName equals: projectName , '-Env1';
		assert: env0Method rowanPackageName equals: projectName , '-Core';
		deny: env1Method origin == env1LoadedMethod;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testDisownEnv1Method [
	"environment-1 instance and class methods of a class of an environment-1 package are disowned,
		and become unpackaged, in their own environment; the class stays packaged"

	| projectName env1Class |
	projectName := 'DisownEnv1Method'.
	self _loadAuditProjectNamed: projectName.
	[ 
	env1Class := Rowan globalNamed: projectName , 'One'.
	{env1Class.
	(env1Class class)}
		do: [ :aBehavior | 
			Rowan packageTools disown
				disownMethod: #'one'
				inClassNamed: env1Class name asString
				isMeta: aBehavior isMeta
				environmentId: 1.
			self
				assert: (aBehavior compiledMethodAt: #'one' environmentId: 1) rowanPackageName
				equals: Rowan unpackagedName ].
	self
		assert: env1Class rowanPackageName equals: projectName , '-Env1';
		assert:
				(self
						_loadedSelectorsOf: projectName
						package: projectName , '-Env1'
						class: env1Class name asString
						isMeta: false)
			equals: #();
		assert:
				(self
						_loadedSelectorsOf: projectName
						package: projectName , '-Env1'
						class: env1Class name asString
						isMeta: true)
			equals: #().
	{env1Class.
	(env1Class class)}
		do: [ :aBehavior | 
			Rowan packageTools adopt
				adoptMethod: #'one'
				inClassNamed: env1Class name asString
				isMeta: aBehavior isMeta
				environmentId: 1
				intoPackageNamed: projectName , '-Env1'.
			self
				assert: (aBehavior compiledMethodAt: #'one' environmentId: 1) rowanPackageName
				equals: projectName , '-Env1' ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testEnv1ExtensionLeavesAnotherProjectsEnv0Method [
	"an environment-1 extension is a different method from an environment-0 method of the same
		selector, so loading it does not take that method away from the project that owns it"

	| targetClass ownerDefinition extenderDefinition |
	self
		_loadProjectNamed: 'EnvShadowOwner'
		configuredBy: [ :theResolvedProject :componentName | 
			| classDef |
			theResolvedProject addPackagesNamed: {'EnvShadowOwner-Core'} toComponentNamed: componentName.
			classDef := RwClassDefinition
				newForClassNamed: 'EnvShadowTarget'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'EnvShadowOwner-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			classDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'answer ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: 'EnvShadowOwner-Core') addClassDefinition: classDef ].
	[ 
	self
		_loadProjectNamed: 'EnvShadowExtender'
		configuredBy: [ :theResolvedProject :componentName | 
			| extensionDef |
			theResolvedProject
				addPackagesNamed: {'EnvShadowExtender-Env1'}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'EnvShadowExtender-Env1'.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'EnvShadowTarget'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'answer ^2' protocol: '*envshadowextender-env1').
			(theResolvedProject packageNamed: 'EnvShadowExtender-Env1')
				addClassExtensionDefinition: extensionDef ].
	targetClass := Rowan globalNamed: 'EnvShadowTarget'.
	ownerDefinition := (Rowan image loadedProjectNamed: 'EnvShadowOwner') asDefinition.
	extenderDefinition := (Rowan image loadedProjectNamed: 'EnvShadowExtender') asDefinition.
	self
		assert: (targetClass compiledMethodAt: #'answer' environmentId: 0) sourceString
			equals: 'answer ^1';
		assert: (targetClass compiledMethodAt: #'answer' environmentId: 1) sourceString
			equals: 'answer ^2';
		assert:
				(((ownerDefinition packageNamed: 'EnvShadowOwner-Core') classDefinitions
					at: 'EnvShadowTarget') instanceMethodDefinitions at: #'answer') source
			equals: 'answer ^1';
		assert:
				(((extenderDefinition packageNamed: 'EnvShadowExtender-Env1') classExtensions
					at: 'EnvShadowTarget') instanceMethodDefinitions at: #'answer') source
			equals: 'answer ^2' ]
		ensure: [ 
			(Rowan image loadedProjectNamed: 'EnvShadowExtender' ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: 'EnvShadowExtender') unload ].
			(Rowan projectNamed: 'EnvShadowOwner') unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testLoadedMethodCategoryInAnotherEnvironmentWithSessionMethodPackage [
	"a loaded method of an environment-1 method that has no category in environment 1 reads no
		category from it, though a session-method package exists; the session-method packages are
		read for environment 1 only on a kernel that has session methods outside environment 0"

	| projectName targetClass method loadedMethod |
	projectName := 'LoadedCategoryOtherEnvSession'.
	self _loadMoveProjectNamed: projectName methodEnv: 0 sessionMethods: true.
	[
	targetClass := Rowan globalNamed: projectName , 'Target'.
	method := targetClass
		compileMethod: 'notInstalled ^1'
		dictionaries: System myUserProfile symbolList
		category: #'other'
		intoMethodDict: false
		intoCategories: nil
		environmentId: 1.
	loadedMethod := RwGsLoadedSymbolDictMethod forMethod: method.
	self assert: loadedMethod _categoryOfHandle isNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testLoadedMethodProtocol [
	"Rowan records the protocol of env-1 methods, persistent and session, from their own environment"

	| projectName loadedDefinition |
	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	projectName := 'MethodEnvProtocol'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| env1CoreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvProtocol-Env1Core'.
					'MethodEnvProtocol-Env1Session'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvProtocol-Env1Core';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvProtocol-Env1Session';
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: 'MethodEnvProtocol-Env1Session'.
			env1CoreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvProtocolOne'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvProtocol-Env1Core'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: 'MethodEnvProtocol-Env1Core')
				addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvProtocolOne'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'sessionOne ^1'
						protocol: '*methodenvprotocol-env1session').
			(theResolvedProject packageNamed: 'MethodEnvProtocol-Env1Session')
				addClassExtensionDefinition: extensionDef ].
	[ 
	loadedDefinition := (Rowan image loadedProjectNamed: projectName) asDefinition.
	self
		assert:
				(((loadedDefinition packageNamed: 'MethodEnvProtocol-Env1Core') classDefinitions
					at: 'MethodEnvProtocolOne') instanceMethodDefinitions at: #'one') protocol
			equals: 'accessing';
		assert:
				(((loadedDefinition packageNamed: 'MethodEnvProtocol-Env1Session') classExtensions
					at: 'MethodEnvProtocolOne') instanceMethodDefinitions at: #'sessionOne') protocol
			equals: '*methodenvprotocol-env1session' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMethodCategoriesOfAnotherEnvironmentWithSessionMethodPackage [
	"the method categories of environment 1 do not include those of the environment-0 session
		methods, though a session-method package exists; the session-method packages are read for
		environment 1 only on a kernel that has session methods outside environment 0"

	| projectName targetClass extensionCategory |
	projectName := 'CategoriesOtherEnvSession'.
	self _loadMoveProjectNamed: projectName methodEnv: 0 sessionMethods: true.
	[ 
	targetClass := Rowan globalNamed: projectName , 'Target'.
	extensionCategory := ('*' , (projectName , '-E1') asLowercase) asSymbol.
	self
		assert: ((targetClass rwMethodCategoriesEnvironmentId: 0) at: extensionCategory) asArray
			equals: #(#'ext');
		deny: ((targetClass rwMethodCategoriesEnvironmentId: 1) includesKey: extensionCategory) ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveDetectedAgainstAPlainProjectDefinition [
	"while the loader moves packages between projects, the project it compares against can be a
		plain definition, which cannot say the method environment of its packages; the environment
		of each loaded package then counts, and a move within environment 1 is still detected"

	| projectName resolvedProject plainDefinition moves |
	projectName := 'MovePlainDefinition'.
	resolvedProject := self _loadSameSelectorProjectNamed: projectName.
	[
	plainDefinition := RwProjectDefinition new
		projectName: projectName;
		packages: (Rowan image loadedProjectNamed: projectName) asDefinition packages;
		yourself.
	self
		_moveInstanceMethod: #'foo'
		ofClassNamed: projectName , 'Base'
		from: projectName , '-Env1'
		to: projectName , '-Env1b'
		in: resolvedProject.
	moves := ((RwProjectSetDefinition new
		addDefinition: resolvedProject;
		yourself)
		compareAgainstBaseForLoader:
			(RwProjectSetDefinition new
				addDefinition: plainDefinition;
				yourself)) movedMethods.
	self
		assert:
			(moves
				collect: [ :each |
					each packageBefore name , '>' , each packageAfter name , ' ' , each methodAfter selector ])
				asArray
		equals: {(projectName , '-Env1>' , projectName , '-Env1b foo')} ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveNewClassVersionEnv0 [
	"a class that moves to another package and gets a new version in the same load, and its
		extension that moves too: the old version's environment-0 methods are no longer Rowan's"

	self _moveToNewVersionMethodEnv: 0 sessionMethods: false
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveNewClassVersionEnv1 [
	"as testMoveNewClassVersionEnv0, in environment 1: the old version's environment-1 methods are
		no longer Rowan's"

	self _moveToNewVersionMethodEnv: 1 sessionMethods: false
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveNewClassVersionEnv1SessionMethods [
	"as testMoveNewClassVersionEnv1, with the extension in session-method packages"

	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	self _moveToNewVersionMethodEnv: 1 sessionMethods: true
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveNewClassVersionSessionMethodStaysSessionMethod [
	"a session-method extension that moves to another session-method package, in the load that
		moves its class to a new version, is a session method of the new version, in environment 0
		and in environment 1"

	| envIds |
	envIds := self _sessionMethodsSupportEnvironments
		ifTrue: [ #(0 1) ]
		ifFalse: [ #(0) ].
	envIds
		do: [ :envId | 
			| projectName resolvedProject newClass |
			projectName := 'MoveNewVersionStaysSession' , envId printString.
			resolvedProject := self
				_loadMoveProjectNamed: projectName
				methodEnv: envId
				sessionMethods: true.
			[ 
			self _moveToNewVersion: resolvedProject named: projectName.
			newClass := Rowan globalNamed: projectName , 'Target'.
			self
				assert: (newClass compiledMethodAt: #'ext' environmentId: envId) rowanPackageName
					equals: projectName , '-E2';
				deny:
						(((newClass persistentMethodDictForEnv: envId) ifNil: [ Dictionary new ])
							includesKey: #'ext')
					description: 'environment ' , envId printString , ': #ext is a persistent method';
				assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
					equals: #() ]
				ensure: [ (Rowan projectNamed: projectName) unload ] ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveSameSelectorOfBothEnvironments [
	"of a selector with a method in environment 0 and another in environment 1, moving each to
		another package of its environment, in one load, moves each within its environment"

	| projectName resolvedProject baseClass |
	projectName := 'MoveSameSelectorBoth'.
	resolvedProject := self _loadSameSelectorProjectNamed: projectName.
	[
	baseClass := Rowan globalNamed: projectName , 'Base'.
	self
		_moveInstanceMethod: #'foo'
			ofClassNamed: projectName , 'Base'
			from: projectName , '-Core'
			to: projectName , '-Core2'
			in: resolvedProject;
		_moveInstanceMethod: #'foo'
			ofClassNamed: projectName , 'Base'
			from: projectName , '-Env1'
			to: projectName , '-Env1b'
			in: resolvedProject.
	self
		assert: (self _methodMovesLoading: resolvedProject)
			equals:
				{(projectName , '-Core>' , projectName , '-Core2 foo').
					(projectName , '-Env1>' , projectName , '-Env1b foo')};
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 0) sourceString
			equals: 'foo ^0';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 0) rowanPackageName
			equals: projectName , '-Core2';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) sourceString
			equals: 'foo ^1';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) rowanPackageName
			equals: projectName , '-Env1b';
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testMoveSameSelectorOfOneEnvironment [
	"of a selector with a method in environment 0 and another in environment 1, moving the one in
		environment 1 to another package moves it, and only it; both methods stay"

	| projectName resolvedProject baseClass |
	projectName := 'MoveSameSelectorOne'.
	resolvedProject := self _loadSameSelectorProjectNamed: projectName.
	[
	baseClass := Rowan globalNamed: projectName , 'Base'.
	self
		_moveInstanceMethod: #'foo'
		ofClassNamed: projectName , 'Base'
		from: projectName , '-Env1'
		to: projectName , '-Env1b'
		in: resolvedProject.
	self
		assert: (self _methodMovesLoading: resolvedProject)
			equals: {(projectName , '-Env1>' , projectName , '-Env1b foo')};
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 0) sourceString
			equals: 'foo ^0';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 0) rowanPackageName
			equals: projectName , '-Core';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) sourceString
			equals: 'foo ^1';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) rowanPackageName
			equals: projectName , '-Env1b';
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testPackageMethodEnv [
	"methods in a package whose methodEnv is 1 are installed in environment 1, not environment 0"

	| projectName baseClass env1Class |
	projectName := 'MethodEnvPackage'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :resolvedProject :componentName |
			| coreDef env1CoreDef extensionDef |
			resolvedProject
				addPackagesNamed:
					{'MethodEnvPackage-Core'.
					'MethodEnvPackage-Env1Core'.
					'MethodEnvPackage-Env1Extensions'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvPackage-Env1Core';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvPackage-Env1Extensions'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvPackage-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			coreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'zero ^0' protocol: 'accessing').
			(resolvedProject packageNamed: 'MethodEnvPackage-Core') addClassDefinition: coreDef.
			env1CoreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvOne'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvPackage-Env1Core'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing').
			(resolvedProject packageNamed: 'MethodEnvPackage-Env1Core')
				addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvBase'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'extensionOne ^1'
								protocol: '*methodenvpackage-env1extensions');
				addClassMethodDefinition:
						(RwMethodDefinition
								newForSource: 'classExtensionOne ^1'
								protocol: '*methodenvpackage-env1extensions').
			(resolvedProject packageNamed: 'MethodEnvPackage-Env1Extensions')
				addClassExtensionDefinition: extensionDef ].
	[
	baseClass := Rowan globalNamed: 'MethodEnvBase'.
	env1Class := Rowan globalNamed: 'MethodEnvOne'.
	self assert: (baseClass compiledMethodAt: #'zero' environmentId: 0 otherwise: nil) notNil.
	{(baseClass -> #'extensionOne').
	(baseClass class -> #'classExtensionOne').
	(env1Class -> #'one')}
		do: [ :assoc |
			self
				assert: (assoc key compiledMethodAt: assoc value environmentId: 1 otherwise: nil) notNil;
				assert: (assoc key compiledMethodAt: assoc value environmentId: 0 otherwise: nil) isNil ] ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testPackageMethodEnvReload [
	"changing the source or protocol of env-1 methods on reload updates them in environment 1"

	| projectName resolvedProject baseClass env1Class |
	projectName := 'MethodEnvReload'.
	resolvedProject := self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef env1CoreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvReload-Core'.
					'MethodEnvReload-Env1Core'.
					'MethodEnvReload-Env1Extensions'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvReload-Env1Core';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvReload-Env1Extensions'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvReloadBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvReload-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			(theResolvedProject packageNamed: 'MethodEnvReload-Core') addClassDefinition: coreDef.
			env1CoreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvReloadOne'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvReload-Env1Core'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing');
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'two ^2' protocol: 'accessing').
			(theResolvedProject packageNamed: 'MethodEnvReload-Env1Core')
				addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvReloadBase'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'extensionOne ^1'
						protocol: '*methodenvreload-env1extensions').
			(theResolvedProject packageNamed: 'MethodEnvReload-Env1Extensions')
				addClassExtensionDefinition: extensionDef ].
	[ 
	((resolvedProject packageNamed: 'MethodEnvReload-Env1Core') classDefinitions
		at: 'MethodEnvReloadOne')
		updateInstanceMethodDefinition:
				(RwMethodDefinition newForSource: 'one ^11' protocol: 'accessing');
		updateInstanceMethodDefinition:
				(RwMethodDefinition newForSource: 'two ^2' protocol: 'testing').
	((resolvedProject packageNamed: 'MethodEnvReload-Env1Extensions') classExtensions
		at: 'MethodEnvReloadBase')
		updateInstanceMethodDefinition:
			(RwMethodDefinition
				newForSource: 'extensionOne ^11'
				protocol: '*methodenvreload-env1extensions').
	resolvedProject load.

	baseClass := Rowan globalNamed: 'MethodEnvReloadBase'.
	env1Class := Rowan globalNamed: 'MethodEnvReloadOne'.
	self
		assert: (env1Class compiledMethodAt: #'one' environmentId: 1 otherwise: nil) sourceString
			equals: 'one ^11';
		assert: (env1Class categoryOfSelector: #'two' environmentId: 1) equals: #'testing';
		assert:
				(baseClass compiledMethodAt: #'extensionOne' environmentId: 1 otherwise: nil)
					sourceString
			equals: 'extensionOne ^11'.
	{(env1Class -> #'one').
	(env1Class -> #'two').
	(baseClass -> #'extensionOne')}
		do: [ :assoc | 
			self
				assert: (assoc key compiledMethodAt: assoc value environmentId: 0 otherwise: nil) isNil ] ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testPackageMethodEnvRemove [
	"removing env-1 methods -- from a class and from an extension -- on reload removes them from
	environment 1, and leaves the env-1 methods that are still there"

	| projectName resolvedProject baseClass env1Class |
	projectName := 'MethodEnvRemove'.
	resolvedProject := self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef env1CoreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvRemove-Core'.
					'MethodEnvRemove-Env1Core'.
					'MethodEnvRemove-Env1Extensions'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvRemove-Env1Core';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvRemove-Env1Extensions'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvRemoveBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvRemove-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			(theResolvedProject packageNamed: 'MethodEnvRemove-Core') addClassDefinition: coreDef.
			env1CoreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvRemoveOne'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvRemove-Env1Core'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing');
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'two ^2' protocol: 'accessing');
				addClassMethodDefinition:
						(RwMethodDefinition newForSource: 'three ^3' protocol: 'accessing').
			(theResolvedProject packageNamed: 'MethodEnvRemove-Env1Core')
				addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvRemoveBase'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
							newForSource: 'extensionOne ^1'
							protocol: '*methodenvremove-env1extensions');
				addInstanceMethodDefinition:
						(RwMethodDefinition
							newForSource: 'extensionTwo ^2'
							protocol: '*methodenvremove-env1extensions').
			(theResolvedProject packageNamed: 'MethodEnvRemove-Env1Extensions')
				addClassExtensionDefinition: extensionDef ].
	[ 
	((resolvedProject packageNamed: 'MethodEnvRemove-Env1Core') classDefinitions
		at: 'MethodEnvRemoveOne')
		removeInstanceMethod: #'two';
		removeClassMethod: #'three'.
	((resolvedProject packageNamed: 'MethodEnvRemove-Env1Extensions') classExtensions
		at: 'MethodEnvRemoveBase') removeInstanceMethod: #'extensionTwo'.
	resolvedProject load.

	baseClass := Rowan globalNamed: 'MethodEnvRemoveBase'.
	env1Class := Rowan globalNamed: 'MethodEnvRemoveOne'.
	{(env1Class -> #'two').
	(env1Class class -> #'three').
	(baseClass -> #'extensionTwo')}
		do: [ :assoc | 
			self
				assert: (assoc key compiledMethodAt: assoc value environmentId: 1 otherwise: nil) isNil ].
	self
		assert: (env1Class compiledMethodAt: #'one' environmentId: 1 otherwise: nil) notNil;
		assert: (baseClass compiledMethodAt: #'extensionOne' environmentId: 1 otherwise: nil) notNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testPackageMethodEnvRemoveNewClassVersion [
	"as testPackageMethodEnvRemoveVersion, in a reload that also makes a new version of the class whose
	env-1 methods are removed: they are absent from the new version, which keeps the others"

	| projectName resolvedProject baseClass env1Class |
	projectName := 'MethodEnvRemoveVersion'.
	resolvedProject := self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef env1CoreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvRemoveVersion-Core'.
					'MethodEnvRemoveVersion-Env1Core'.
					'MethodEnvRemoveVersion-Env1Extensions'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvRemoveVersion-Env1Core';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvRemoveVersion-Env1Extensions'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvRemoveVersionBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvRemoveVersion-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			(theResolvedProject packageNamed: 'MethodEnvRemoveVersion-Core') addClassDefinition: coreDef.
			env1CoreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvRemoveVersionOne'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvRemoveVersion-Env1Core'
				comment: ''
				pools: #()
				type: 'normal'.
			env1CoreDef
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'one ^1' protocol: 'accessing');
				addInstanceMethodDefinition:
						(RwMethodDefinition newForSource: 'two ^2' protocol: 'accessing');
				addClassMethodDefinition:
						(RwMethodDefinition newForSource: 'three ^3' protocol: 'accessing').
			(theResolvedProject packageNamed: 'MethodEnvRemoveVersion-Env1Core')
				addClassDefinition: env1CoreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvRemoveVersionBase'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
							newForSource: 'extensionOne ^1'
							protocol: '*methodenvremove-env1extensions');
				addInstanceMethodDefinition:
						(RwMethodDefinition
							newForSource: 'extensionTwo ^2'
							protocol: '*methodenvremove-env1extensions').
			(theResolvedProject packageNamed: 'MethodEnvRemoveVersion-Env1Extensions')
				addClassExtensionDefinition: extensionDef ].
	[ 
	((resolvedProject packageNamed: 'MethodEnvRemoveVersion-Env1Core') classDefinitions
		at: 'MethodEnvRemoveVersionOne')
		removeInstanceMethod: #'two';
		removeClassMethod: #'three';
		instVarNames: #('added').
	((resolvedProject packageNamed: 'MethodEnvRemoveVersion-Env1Extensions') classExtensions
		at: 'MethodEnvRemoveVersionBase') removeInstanceMethod: #'extensionTwo'.
	resolvedProject load.

	baseClass := Rowan globalNamed: 'MethodEnvRemoveVersionBase'.
	env1Class := Rowan globalNamed: 'MethodEnvRemoveVersionOne'.
	self assert: env1Class instVarNames equals: #(#'added').
	self assert: env1Class classHistory size equals: 2.
	{(env1Class -> #'two').
	(env1Class class -> #'three').
	(baseClass -> #'extensionTwo')}
		do: [ :assoc | 
			self
				assert: (assoc key compiledMethodAt: assoc value environmentId: 1 otherwise: nil) isNil ].
	self
		assert: (env1Class compiledMethodAt: #'one' environmentId: 1 otherwise: nil) notNil;
		assert: (baseClass compiledMethodAt: #'extensionOne' environmentId: 1 otherwise: nil) notNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testRemoveAndAddSameSelectorInAnotherEnvironmentIsNotAMove [
	"removing a method in environment 0 and adding one of the same selector in environment 1, in
		one load, is a removal and an addition, not a move: the method of environment 0 goes"

	| projectName resolvedProject baseClass |
	projectName := 'RemoveAddSameSelector'.
	resolvedProject := self _loadSameSelectorProjectNamed: projectName.
	[
	baseClass := Rowan globalNamed: projectName , 'Base'.
	self
		_removeInstanceMethod: #'foo'
		ofClassNamed: projectName , 'Base'
		from: projectName , '-Env1'
		in: resolvedProject.
	resolvedProject load.
	self
		_removeInstanceMethod: #'foo'
			ofClassNamed: projectName , 'Base'
			from: projectName , '-Core'
			in: resolvedProject;
		_addInstanceMethodSource: 'foo ^1'
			ofClassNamed: projectName , 'Base'
			to: projectName , '-Env1b'
			in: resolvedProject.
	self
		assert: (self _methodMovesLoading: resolvedProject) equals: #();
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 0 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) sourceString
			equals: 'foo ^1';
		assert: (baseClass compiledMethodAt: #'foo' environmentId: 1) rowanPackageName
			equals: projectName , '-Env1b';
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testRemoveSelectorEnvironmentId [
	"rwRemoveSelector:environmentId: removes the packaged method of its environment: an
		environment-1 method of a class and of its metaclass, and an environment-1 extension whose
		selector environment 0 also has, which is left in its own package"

	| projectName baseClass env1Class |
	projectName := 'RemoveSelectorEnv'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	env1Class := Rowan globalNamed: projectName , 'One'.
	env1Class rwRemoveSelector: #'one' environmentId: 1.
	env1Class class rwRemoveSelector: #'one' environmentId: 1.
	baseClass rwRemoveSelector: #'one' environmentId: 1.
	self
		assert: (env1Class compiledMethodAt: #'one' environmentId: 1 otherwise: nil) isNil;
		assert: (env1Class class compiledMethodAt: #'one' environmentId: 1 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'one' environmentId: 1 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'two' environmentId: 1 otherwise: nil) notNil;
		assert: (baseClass compiledMethodAt: #'one' environmentId: 0) rowanPackageName
			equals: projectName , '-Core';
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Env1'
					class: projectName , 'One'
					isMeta: false)
			equals: #();
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Env1'
					class: projectName , 'One'
					isMeta: true)
			equals: #();
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Env1'
					class: projectName , 'Base'
					isMeta: false)
			equals: #(#'two');
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Core'
					class: projectName , 'Base'
					isMeta: false)
			equals: #(#'one');
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testRemoveSelectorEnvironmentIdByKernel [
	"the kernel's removeSelector:environmentId: removes a packaged environment-1 method through
		Rowan, in environment 1, and leaves the environment-0 method of the same selector in its own
		package"

	| projectName baseClass |
	projectName := 'RemoveSelectorEnvKernel'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass removeSelector: #'one' environmentId: 1.
	baseClass removeSelector: #'two' environmentId: 1.
	self
		assert: (baseClass compiledMethodAt: #'one' environmentId: 1 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'two' environmentId: 1 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'one' environmentId: 0) rowanPackageName
			equals: projectName , '-Core';
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Env1'
					class: projectName , 'Base'
					isMeta: false)
			equals: #();
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Core'
					class: projectName , 'Base'
					isMeta: false)
			equals: #(#'one');
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testRemoveSelectorEnvironmentIdSessionMethod [
	"rwRemoveSelector:environmentId: removes an environment-1 session-method extension, and leaves
		the environment-0 method of the same selector"

	| projectName baseClass |
	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	projectName := 'RemoveSelectorEnvSession'.
	self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef extensionDef |
			theResolvedProject
				packageConvention: 'Rowan';
				addPackagesNamed:
					{(projectName , '-Core').
					(projectName , '-Session')}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Session';
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: projectName , '-Session'.
			coreDef := RwClassDefinition
				newForClassNamed: projectName , 'Base'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: projectName , '-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			coreDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'one ^0' protocol: 'zero').
			(theResolvedProject packageNamed: projectName , '-Core') addClassDefinition: coreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: projectName , 'Base'.
			extensionDef
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'one ^1'
								protocol: '*' , (projectName , '-Session') asLowercase);
				addInstanceMethodDefinition:
						(RwMethodDefinition
								newForSource: 'sessionOne ^1'
								protocol: '*' , (projectName , '-Session') asLowercase).
			(theResolvedProject packageNamed: projectName , '-Session')
				addClassExtensionDefinition: extensionDef ].
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass rwRemoveSelector: #'one' environmentId: 1.
	self
		assert: (baseClass compiledMethodAt: #'one' environmentId: 1 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'sessionOne' environmentId: 1 otherwise: nil) notNil;
		assert: (baseClass compiledMethodAt: #'one' environmentId: 0) rowanPackageName
			equals: projectName , '-Core';
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Session'
					class: projectName , 'Base'
					isMeta: false)
			equals: #(#'sessionOne');
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testRemoveSelectorEnvironmentZero [
	"rwRemoveSelector: still removes the packaged method of environment 0, and leaves the
		environment-1 method of the same selector in its own package"

	| projectName baseClass |
	projectName := 'RemoveSelectorEnvZero'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass rwRemoveSelector: #'one'.
	self
		assert: (baseClass compiledMethodAt: #'one' environmentId: 0 otherwise: nil) isNil;
		assert: (baseClass compiledMethodAt: #'one' environmentId: 1) rowanPackageName
			equals: projectName , '-Env1';
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Core'
					class: projectName , 'Base'
					isMeta: false)
			equals: #();
		assert:
				(self
					_loadedSelectorsOf: projectName
					package: projectName , '-Env1'
					class: projectName , 'Base'
					isMeta: false)
			equals: #(#'one' #'two');
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testSessionMethodEnv [
	"an env-1 extension kept in session methods is a session method of environment 1: found in environment 1,
		not in environment 0, and in neither persistent method dictionary; changing and removing it work too"

	| projectName resolvedProject baseClass persistentAbsent |
	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	projectName := 'MethodEnvSession'.
	resolvedProject := self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvSession-Core'.
					'MethodEnvSession-Env1Extensions'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvSession-Env1Extensions';
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: 'MethodEnvSession-Env1Extensions'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvSessionBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvSession-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			(theResolvedProject packageNamed: 'MethodEnvSession-Core') addClassDefinition: coreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvSessionBase'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition
						newForSource: 'sessionOne ^1'
						protocol: '*methodenvsession-env1extensions').
			(theResolvedProject packageNamed: 'MethodEnvSession-Env1Extensions')
				addClassExtensionDefinition: extensionDef ].
	[ 
	baseClass := Rowan globalNamed: 'MethodEnvSessionBase'.
	persistentAbsent := [ :envId | 
	((baseClass persistentMethodDictForEnv: envId) ifNil: [ Dictionary new ])
		includesKey: #'sessionOne' ].
	self
		assert:
				(baseClass compiledMethodAt: #'sessionOne' environmentId: 1 otherwise: nil) sourceString
			equals: 'sessionOne ^1';
		assert: (baseClass compiledMethodAt: #'sessionOne' environmentId: 0 otherwise: nil) isNil;
		deny: (persistentAbsent value: 0);
		deny: (persistentAbsent value: 1).

	((resolvedProject packageNamed: 'MethodEnvSession-Env1Extensions') classExtensions
		at: 'MethodEnvSessionBase')
		updateInstanceMethodDefinition:
			(RwMethodDefinition
				newForSource: 'sessionOne ^11'
				protocol: '*methodenvsession-env1extensions').
	resolvedProject load.
	self
		assert:
				(baseClass compiledMethodAt: #'sessionOne' environmentId: 1 otherwise: nil) sourceString
			equals: 'sessionOne ^11';
		assert: (baseClass compiledMethodAt: #'sessionOne' environmentId: 0 otherwise: nil) isNil.

	((resolvedProject packageNamed: 'MethodEnvSession-Env1Extensions') classExtensions
		at: 'MethodEnvSessionBase') removeInstanceMethod: #'sessionOne'.
	resolvedProject load.
	self
		assert: (baseClass compiledMethodAt: #'sessionOne' environmentId: 1 otherwise: nil) isNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testSessionMethodEnvMove [
	"moving an env-1 extension between a persistent and a session-method package keeps it in environment 1,
		as a persistent method or a session method respectively"

	| projectName resolvedProject baseClass extensions isPersistentIn moveTo loadedProtocolIn |
	self _sessionMethodsSupportEnvironments
		ifFalse: [ ^ self ].
	projectName := 'MethodEnvMove'.
	resolvedProject := self
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			| coreDef extensionDef |
			theResolvedProject
				addPackagesNamed:
					{'MethodEnvMove-Core'.
					'MethodEnvMove-Persistent'.
					'MethodEnvMove-Session'}
				toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvMove-Persistent';
				gemstoneSetMethodEnv: 1 forPackageNamed: 'MethodEnvMove-Session';
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: 'MethodEnvMove-Session'.
			coreDef := RwClassDefinition
				newForClassNamed: 'MethodEnvMoveBase'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'MethodEnvMove-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			(theResolvedProject packageNamed: 'MethodEnvMove-Core') addClassDefinition: coreDef.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'MethodEnvMoveBase'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'mover ^1' protocol: '*methodenvmove-persistent').
			(theResolvedProject packageNamed: 'MethodEnvMove-Persistent')
				addClassExtensionDefinition: extensionDef.
			(theResolvedProject packageNamed: 'MethodEnvMove-Session')
				addClassExtensionDefinition:
					(RwClassExtensionDefinition newForClassNamed: 'MethodEnvMoveBase') ].
	extensions := [ :packageName | 
	(resolvedProject packageNamed: packageName) classExtensions at: 'MethodEnvMoveBase' ].
	isPersistentIn := [ :envId | 
	((baseClass persistentMethodDictForEnv: envId) ifNil: [ Dictionary new ])
		includesKey: #'mover' ].
	loadedProtocolIn := [ :packageName | 
	((((Rowan image loadedProjectNamed: projectName) asDefinition packageNamed: packageName)
		classExtensions at: 'MethodEnvMoveBase' ifAbsent: [  ])
		ifNotNil: [ :extension | extension instanceMethodDefinitions at: #'mover' ifAbsent: [  ] ])
		ifNotNil: [ :methodDefinition | methodDefinition protocol ] ].
	moveTo := [ :fromPackageName :toPackageName | 
	(extensions value: fromPackageName) removeInstanceMethod: #'mover'.
	(extensions value: toPackageName)
		addInstanceMethodDefinition:
			(RwMethodDefinition
				newForSource: 'mover ^1'
				protocol: '*' , toPackageName asLowercase).
	resolvedProject load ].
	[ 
	baseClass := Rowan globalNamed: 'MethodEnvMoveBase'.
	self
		assert: (isPersistentIn value: 1);
		deny: (isPersistentIn value: 0).

	moveTo value: 'MethodEnvMove-Persistent' value: 'MethodEnvMove-Session'.
	self
		deny: (isPersistentIn value: 1);
		deny: (isPersistentIn value: 0);
		assert: (baseClass compiledMethodAt: #'mover' environmentId: 1 otherwise: nil) notNil;
		assert: (baseClass compiledMethodAt: #'mover' environmentId: 0 otherwise: nil) isNil;
		assert: (loadedProtocolIn value: 'MethodEnvMove-Session')
			equals: '*methodenvmove-session';
		assert: (loadedProtocolIn value: 'MethodEnvMove-Persistent') isNil.

	moveTo value: 'MethodEnvMove-Session' value: 'MethodEnvMove-Persistent'.
	self
		assert: (isPersistentIn value: 1);
		deny: (isPersistentIn value: 0);
		assert: (baseClass compiledMethodAt: #'mover' environmentId: 0 otherwise: nil) isNil;
		assert: (baseClass categoryOfSelector: #'mover' environmentId: 1)
			equals: #'*methodenvmove-persistent';
		assert: (loadedProtocolIn value: 'MethodEnvMove-Persistent')
			equals: '*methodenvmove-persistent';
		assert: (loadedProtocolIn value: 'MethodEnvMove-Session') isNil ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testSessionMethodShadowsAnotherProjectsMethod [
	"a session-method extension shadows a persistent method that another project owns: it does not
		replace that method, so the method stays in its own project and package, unchanged"

	| targetClass ownerDefinition extenderDefinition |
	self
		_loadProjectNamed: 'ShadowOwner'
		configuredBy: [ :theResolvedProject :componentName | 
			| classDef |
			theResolvedProject addPackagesNamed: {'ShadowOwner-Core'} toComponentNamed: componentName.
			classDef := RwClassDefinition
				newForClassNamed: 'ShadowTarget'
				super: 'Object'
				instvars: #()
				classinstvars: #()
				classvars: #()
				category: 'ShadowOwner-Core'
				comment: ''
				pools: #()
				type: 'normal'.
			classDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'answer ^1' protocol: 'accessing').
			(theResolvedProject packageNamed: 'ShadowOwner-Core') addClassDefinition: classDef ].
	[ 
	self
		_loadProjectNamed: 'ShadowExtender'
		configuredBy: [ :theResolvedProject :componentName | 
			| extensionDef |
			theResolvedProject
				addPackagesNamed: {'ShadowExtender-Session'}
					toComponentNamed: componentName;
				gemstoneSetUseSessionMethodsForExtensions: true
					forPackageNamed: 'ShadowExtender-Session'.
			extensionDef := RwClassExtensionDefinition newForClassNamed: 'ShadowTarget'.
			extensionDef
				addInstanceMethodDefinition:
					(RwMethodDefinition newForSource: 'answer ^2' protocol: '*shadowextender-session').
			(theResolvedProject packageNamed: 'ShadowExtender-Session')
				addClassExtensionDefinition: extensionDef ].
	targetClass := Rowan globalNamed: 'ShadowTarget'.
	ownerDefinition := (Rowan image loadedProjectNamed: 'ShadowOwner') asDefinition.
	extenderDefinition := (Rowan image loadedProjectNamed: 'ShadowExtender') asDefinition.
	self
		assert: targetClass new answer equals: 2;
		assert: ((targetClass persistentMethodDictForEnv: 0) at: #'answer') sourceString
			equals: 'answer ^1';
		assert:
				(((ownerDefinition packageNamed: 'ShadowOwner-Core') classDefinitions
					at: 'ShadowTarget') instanceMethodDefinitions at: #'answer') source
			equals: 'answer ^1';
		assert:
				(((extenderDefinition packageNamed: 'ShadowExtender-Session') classExtensions
					at: 'ShadowTarget') instanceMethodDefinitions at: #'answer') source
			equals: 'answer ^2' ]
		ensure: [ 
			(Rowan image loadedProjectNamed: 'ShadowExtender' ifAbsent: [  ])
				ifNotNil: [ :ignored | (Rowan projectNamed: 'ShadowExtender') unload ].
			(Rowan projectNamed: 'ShadowOwner') unload ]
]

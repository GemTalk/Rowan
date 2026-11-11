"
Tests of the repairs of UpgradeRowanV3, on projects loaded for the test. The projects are those of
RwMethodEnvironmentTest, so the Rowan tests must be loaded.
"
Class {
	#name : 'UpgradeRowanV3Test',
	#superclass : 'RwAbstractTest',
	#category : 'RowanUpgrade-Tests'
}

{ #category : 'private' }
UpgradeRowanV3Test >> _assertRepairClassesNotIdenticalSessionMethodRefusedInEnvironment: envId [
	"the repair of a class of a package of environment envId whose loaded class is of another class
		(as for an older version of it), when the class has an unpackaged session method #sess of
		environment envId, stops with the adopt tool's error that names the session method, and
		changes nothing: the loaded class stays, with its handle"

	| projectName className packageName theClass loadedClass otherClass sessMethod methodEnvironmentTest |
	methodEnvironmentTest := RwMethodEnvironmentTest new.
	projectName := 'UpgradeRepairClassSession' , envId printString.
	className := projectName
		,
			(envId = 0
				ifTrue: [ 'Base' ]
				ifFalse: [ 'One' ]).
	packageName := projectName
		,
			(envId = 0
				ifTrue: [ '-Core' ]
				ifFalse: [ '-Env1' ]).
	self _loadAuditProjectNamed: projectName.
	theClass := Rowan globalNamed: className.
	loadedClass := (Rowan image loadedPackageNamed: packageName) loadedClasses at: className.
	otherClass := Object
		subclass: className
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: SymbolDictionary new
		options: #().
	[ 
	loadedClass handle: otherClass.
	sessMethod := methodEnvironmentTest
		_addSessionMethod: 'sess ^42'
		to: theClass
		environmentId: envId.
	self
		assert:
			(self
				_errorTextOf: [ UpgradeRowanV3 new repairClassesNotIdentical: className inPackageNamed: packageName ])
		equals:
			'The method ' , className printString , '>>sess of method environment ' , envId printString
				, ' is a session method of the GsPackage '
				, (methodEnvironmentTest _sessionMethodPackageOf: theClass) name asString printString
				, ' and cannot be adopted'.
	self
		assert: ((Rowan image loadedPackageNamed: packageName) loadedClasses at: className ifAbsent: [  ])
			identical: loadedClass;
		assert: loadedClass handle identical: otherClass;
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName;
		assert: ((theClass persistentMethodDictForEnv: envId) includesKey: #'sess') not ]
		ensure: [ 
			sessMethod
				ifNotNil: [ methodEnvironmentTest _removeSessionMethod: #'sess' from: theClass environmentId: envId ].
			loadedClass handle: theClass.
			(Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _assertRepairMissingLoadedMethodSessionMethodRefusedInEnvironment: envId [
	"an unpackaged session method #three of environment envId of a class of an environment-0
		package, which the audit reports as missing its loaded method, is not adopted by the repair:
		it stops with the adopt tool's error that names the session method, and changes nothing"

	| projectName theClass sessMethod methodEnvironmentTest auditMessages |
	methodEnvironmentTest := RwMethodEnvironmentTest new.
	projectName := 'UpgradeRepairSession' , envId printString.
	self _loadAuditProjectNamed: projectName.
	[ 
	theClass := Rowan globalNamed: projectName , 'Base'.
	[ 
	sessMethod := methodEnvironmentTest
		_addSessionMethod: 'three ^3'
		to: theClass
		environmentId: envId.
	auditMessages := ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray.
	self
		assert: auditMessages
		equals: {('Missing loaded method: ' , theClass name asString , '>>three')}.
	self
		assert: (self _errorTextOf: [ self _upgradeRepairAuditOf: projectName ])
		equals:
			'The method ' , theClass name asString printString , '>>three of method environment '
				, envId printString , ' is a session method of the GsPackage '
				, (methodEnvironmentTest _sessionMethodPackageOf: theClass) name asString printString
				, ' and cannot be adopted'.
	self
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName;
		assert: ((theClass persistentMethodDictForEnv: envId) includesKey: #'three') not;
		assert: (theClass rwCompiledMethodAt: #'three' environmentId: envId) identical: sessMethod;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: auditMessages ]
		ensure: [ methodEnvironmentTest _removeSessionMethod: #'three' from: theClass environmentId: envId ] ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _assertRepairMissingLoadedMethodShadowedBySessionMethodInEnvironment: envId [
	"a method #one of environment envId that lost the reference to its loaded method, shadowed by an
		unpackaged session method #one of the same environment: the repair gives the loaded method
		back to the persistent method, not to the session method"

	| projectName packageName theClass persistentMethod loadedMethod sessMethod methodEnvironmentTest |
	methodEnvironmentTest := RwMethodEnvironmentTest new.
	projectName := 'UpgradeRepairShadowed' , envId printString.
	packageName := projectName
		,
			(envId = 0
				ifTrue: [ '-Core' ]
				ifFalse: [ '-Env1' ]).
	self _loadAuditProjectNamed: projectName.
	[ 
	theClass := Rowan globalNamed: projectName , 'Base'.
	persistentMethod := theClass compiledMethodAt: #'one' environmentId: envId.
	loadedMethod := persistentMethod origin.
	persistentMethod _origin: nil.
	[ 
	sessMethod := methodEnvironmentTest
		_addSessionMethod: 'one ^11'
		to: theClass
		environmentId: envId.
	UpgradeRowanV3 new
		repairMissingLoadedMethod: theClass name asString , ' >> one'
		inClassNamed: theClass name asString
		isMeta: false
		inPackageNamed: packageName
		environmentId: envId.
	self
		assert: persistentMethod origin identical: loadedMethod;
		assert: loadedMethod handle identical: persistentMethod;
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName ]
		ensure: [ 
			sessMethod
				ifNotNil: [ methodEnvironmentTest _removeSessionMethod: #'one' from: theClass environmentId: envId ] ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _assertRepairMissingLoadedMethodShadowedNoPersistentMethodRefusedInEnvironment: envId [
	"a method #one of environment envId removed without telling Rowan, so that its loaded method
		refers to a method the class no longer has, and an unpackaged session method #one of the same
		environment: the session method shadows no persistent method of the loaded method, so the
		repair stops with an error that names the session method, and changes nothing"

	| projectName packageName theClass oldMethod loadedMethod sessMethod methodEnvironmentTest |
	methodEnvironmentTest := RwMethodEnvironmentTest new.
	projectName := 'UpgradeRepairShadowedGone' , envId printString.
	packageName := projectName
		,
			(envId = 0
				ifTrue: [ '-Core' ]
				ifFalse: [ '-Env1' ]).
	self _loadAuditProjectNamed: projectName.
	[ 
	theClass := Rowan globalNamed: projectName , 'Base'.
	oldMethod := theClass compiledMethodAt: #'one' environmentId: envId.
	loadedMethod := oldMethod origin.
	theClass _removeUnPackagedSelector: 'one' environmentId: envId.
	[ 
	sessMethod := methodEnvironmentTest
		_addSessionMethod: 'one ^11'
		to: theClass
		environmentId: envId.
	self
		assert:
			(self
				_errorTextOf: [ 
					UpgradeRowanV3 new
						repairMissingLoadedMethod: theClass name asString , ' >> one'
						inClassNamed: theClass name asString
						isMeta: false
						inPackageNamed: packageName
						environmentId: envId ])
		equals:
			'  Could not repair missing loaded method: ' , theClass name asString
				, '>>one (the method of method environment ' , envId printString
				, ' is a session method of the GsPackage '
				, (methodEnvironmentTest _sessionMethodPackageOf: theClass) name asString printString
				, ', which shadows no persistent method of the loaded method of package '
				, packageName , ')'.
	self
		assert: sessMethod rowanPackageName equals: Rowan unpackagedName;
		assert: loadedMethod handle identical: oldMethod;
		assert: oldMethod origin identical: loadedMethod;
		assert: ((theClass persistentMethodDictForEnv: envId) includesKey: #'one') not ]
		ensure: [ 
			sessMethod
				ifNotNil: [ methodEnvironmentTest _removeSessionMethod: #'one' from: theClass environmentId: envId ] ] ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _auditDetailsOf: projectName [
	^ RwMethodEnvironmentTest new _auditDetailsOf: projectName
]

{ #category : 'private' }
UpgradeRowanV3Test >> _errorTextOf: aBlock [
	"the message text of the error aBlock raises, or nil"

	^ [ 
	aBlock value.
	nil ]
		on: Error
		do: [ :ex | ex return: ex messageText ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _loadAuditProjectNamed: projectName [
	"a class <projectName>Base with #one in environment 0, category 'zero', and an environment-1
		extension of it with #one and #two, category '*<projectName>-env1'; and a class
		<projectName>One whose instance and class methods #one are in environment 1, category
		'accessing'"

	^ RwMethodEnvironmentTest new _loadAuditProjectNamed: projectName
]

{ #category : 'private' }
UpgradeRowanV3Test >> _loadUnpackagedExtensionProjectNamed: projectName [
	"in the RowanHybrid convention, whose audit checks the selectors of the extension categories of
		an unpackaged class: an unpackaged class <projectName>Class, extended with #one in
		environment 0 by -Ext0 and with #one and #two in environment 1 by -Env1, each in its
		package's extension category; answer the class"

	| className theClass |
	className := projectName , 'Class'.
	Rowan image newOrExistingSymbolDictionaryNamed: self _symbolDictionaryName1.
	theClass := Object
		subclass: className
		instVarNames: #()
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		inDictionary: (Rowan globalNamed: self _symbolDictionaryName1)
		options: #().
	RwMethodEnvironmentTest new
		_loadProjectNamed: projectName
		configuredBy: [ :theResolvedProject :componentName | 
			theResolvedProject
				packageConvention: 'RowanHybrid';
				addPackagesNamed:
					{(projectName , '-Ext0').
					(projectName , '-Env1')}
					toComponentNamed: componentName;
				gemstoneSetMethodEnv: 1 forPackageNamed: projectName , '-Env1'.
			#('-Ext0' '-Env1')
				do: [ :suffix | 
					| extensionDef |
					extensionDef := RwClassExtensionDefinition newForClassNamed: className.
					(suffix = '-Env1'
						ifTrue: [ #('one ^1' 'two ^2') ]
						ifFalse: [ #('one ^1') ])
						do: [ :source | 
							extensionDef
								addInstanceMethodDefinition:
									(RwMethodDefinition
										newForSource: source
										protocol: '*' , (projectName , suffix) asLowercase) ].
					(theResolvedProject packageNamed: projectName , suffix)
						addClassExtensionDefinition: extensionDef ] ].
	^ theClass
]

{ #category : 'private' }
UpgradeRowanV3Test >> _repairAuditOf: projectName [
	"repair every differentMethodCategory detail of the audit of the named project, as the upgrade
		does"

	| upgrader |
	upgrader := UpgradeRowanV3 new.
	(self _auditDetailsOf: projectName)
		do: [ :each | 
			self assert: each reason equals: #'differentMethodCategory'.
			upgrader repairDifferentMethodCategory: each ]
]

{ #category : 'private' }
UpgradeRowanV3Test >> _upgradeRepairAuditOf: projectName [
	"audit the named project and repair what the audit finds, as the upgrade repairs a customer
		project"

	| upgrader |
	upgrader := UpgradeRowanV3 new.
	upgrader
		auditForProjectsNamed: {projectName};
		repairAuditFailures: upgrader customerRepairMap
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairClassesNotIdenticalSessionMethodEnv0Error [
	"a class whose new version has an environment-0 session method is not adopted by the repair"

	self _assertRepairClassesNotIdenticalSessionMethodRefusedInEnvironment: 0
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairClassesNotIdenticalSessionMethodEnv1Error [
	"a class whose new version has an environment-1 session method is not adopted by the repair"

	(RwMethodEnvironmentTest new _sessionMethodsSupportEnvironments)
		ifFalse: [ ^ self ].
	self _assertRepairClassesNotIdenticalSessionMethodRefusedInEnvironment: 1
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairDifferentMethodCategoryEnv0 [
	"an environment-0 method in the wrong category is moved back to its loaded category, and the
		environment-1 method of the same selector is left alone"

	| projectName baseClass |
	projectName := 'UpgradeRepairCategoryEnv0'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass
		addCategory: 'moved' environmentId: 0;
		moveMethod: #'one' toCategory: 'moved' environmentId: 0.
	self _repairAuditOf: projectName.
	self
		assert: (baseClass categoryOfSelector: #'one' environmentId: 0) equals: #'zero';
		assert: (baseClass categoryOfSelector: #'one' environmentId: 1)
			equals: ('*' , (projectName , '-Env1') asLowercase) asSymbol;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairDifferentMethodCategoryEnv1 [
	"environment-1 methods in the wrong category -- of a class and of its metaclass, and an extension
		whose selector environment 0 also has -- are moved back to their loaded categories in
		environment 1, and the environment-0 method of the same selector is left alone"

	| projectName baseClass env1Class |
	projectName := 'UpgradeRepairCategoryEnv1'.
	self _loadAuditProjectNamed: projectName.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	env1Class := Rowan globalNamed: projectName , 'One'.
	{baseClass.
	env1Class.
	(env1Class class)}
		do: [ :aBehavior | 
			aBehavior
				addCategory: 'moved' environmentId: 1;
				moveMethod: #'one' toCategory: 'moved' environmentId: 1 ].
	self _repairAuditOf: projectName.
	self
		assert: (env1Class categoryOfSelector: #'one' environmentId: 1) equals: #'accessing';
		assert: (env1Class class categoryOfSelector: #'one' environmentId: 1)
			equals: #'accessing';
		assert: (baseClass categoryOfSelector: #'one' environmentId: 1)
			equals: ('*' , (projectName , '-Env1') asLowercase) asSymbol;
		assert: (baseClass categoryOfSelector: #'one' environmentId: 0) equals: #'zero';
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairDifferentMethodCategoryEnv1SessionMethod [
	"an environment-1 session method in the wrong category is moved back to its loaded category in
		environment 1"

	| projectName baseClass |
	(RwMethodEnvironmentTest new _sessionMethodsSupportEnvironments)
		ifFalse: [ ^ self ].
	projectName := 'UpgradeRepairCategorySession'.
	RwMethodEnvironmentTest new
		_loadExtensionCategoryProjectNamed: projectName
		convention: 'Rowan'
		sessionMethods: true.
	[ 
	baseClass := Rowan globalNamed: projectName , 'Base'.
	baseClass
		addCategory: 'moved' environmentId: 1;
		moveMethod: #'two' toCategory: 'moved' environmentId: 1.
	self _repairAuditOf: projectName.
	self
		assert: (baseClass rwCategoryOfSelector: #'two' environmentId: 1)
			equals: ('*' , (projectName , '-Env1') asLowercase) asSymbol;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingCompiledMethodNoLoadedClassError [
	"the repair of a missing compiled method of a class that the package neither defines nor
		extends stops with an error that names the method and the package"

	| projectName className |
	projectName := 'UpgradeRepairCompiledNoClass'.
	className := projectName , 'One'.
	self _loadAuditProjectNamed: projectName.
	[ 
	self
		assert:
			(self
				_errorTextOf: [ 
					UpgradeRowanV3 new
						repairMissingCompiledMethod: className , ' >> one'
						inClassNamed: className
						isMeta: false
						inPackageNamed: projectName , '-Core' ])
		equals:
			'  Could not repair missing compiled method: ' , className , '>>one for package '
				, projectName , '-Core (No loaded class or loaded extension class found for '
				, className printString , ' in package ' , projectName , '-Core)' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodEnv1 [
	"an environment-1 method that lost the reference to its loaded method gets it back, and the
		environment-0 method of the same selector, of another package, keeps its own"

	| projectName theClass env0Method env1Method env0LoadedMethod env1LoadedMethod |
	projectName := 'UpgradeRepairMissingLoaded'.
	theClass := self _loadUnpackagedExtensionProjectNamed: projectName.
	[ 
	env0Method := theClass compiledMethodAt: #'one' environmentId: 0.
	env1Method := theClass compiledMethodAt: #'one' environmentId: 1.
	env0LoadedMethod := env0Method origin.
	env1LoadedMethod := env1Method origin.
	env1Method _origin: nil.
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each reason ]) asArray
		equals: #(#'missingLoadedMethod').
	self _upgradeRepairAuditOf: projectName.
	self
		assert: env1Method origin identical: env1LoadedMethod;
		assert: env1LoadedMethod handle identical: env1Method;
		assert: env0Method origin identical: env0LoadedMethod;
		assert: env0LoadedMethod handle identical: env0Method;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodEnv1NotFound [
	"an environment-1 method whose loaded method is gone is adopted, in environment 1, into the
		package of the audit detail, and is not given the loaded method of the environment-0 method
		of the same selector, of another package"

	| projectName theClass env0Method env1Method env0LoadedMethod |
	projectName := 'UpgradeRepairMissingLoadedGone'.
	theClass := self _loadUnpackagedExtensionProjectNamed: projectName.
	[ 
	env0Method := theClass compiledMethodAt: #'one' environmentId: 0.
	env1Method := theClass compiledMethodAt: #'one' environmentId: 1.
	env0LoadedMethod := env0Method origin.
	((Rowan image loadedPackageNamed: projectName , '-Env1')
		classOrExtensionForClassNamed: theClass name asString
		ifAbsent: [  ]) loadedInstanceMethods removeKey: 'one'.
	env1Method _origin: nil.
	self _upgradeRepairAuditOf: projectName.
	self
		assert: env1Method rowanPackageName equals: projectName , '-Env1';
		assert: env1Method origin handle identical: env1Method;
		assert: env0Method origin identical: env0LoadedMethod;
		assert: env0LoadedMethod handle identical: env0Method;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodEnv1OfEnv0Class [
	"an environment-1 method of a class of an environment-0 package, added without telling Rowan,
		is adopted in environment 1 into the environment-1 package of the project that extends the
		class, not into the environment-0 package of the audit detail"

	| projectName theClass env1Method |
	projectName := 'UpgradeRepairEnv1OfEnv0Class'.
	self _loadAuditProjectNamed: projectName.
	[ 
	theClass := Rowan globalNamed: projectName , 'Base'.
	theClass
		compileMethod: 'three ^3'
		dictionaries: System myUserProfile symbolList
		category: '*' , (projectName , '-Env1') asLowercase
		environmentId: 1.
	env1Method := theClass compiledMethodAt: #'three' environmentId: 1.
	self _upgradeRepairAuditOf: projectName.
	self
		assert: env1Method rowanPackageName equals: projectName , '-Env1';
		assert: env1Method origin handle identical: env1Method;
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
			equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodNoLoadedClassError [
	"the repair of a missing loaded method of a class that the package neither defines nor extends
		stops with an error that names the method"

	| projectName className |
	projectName := 'UpgradeRepairLoadedNoClass'.
	className := projectName , 'One'.
	self _loadAuditProjectNamed: projectName.
	[ 
	self
		assert:
			(self
				_errorTextOf: [ 
					UpgradeRowanV3 new
						repairMissingLoadedMethod: className , ' class >> one'
						inClassNamed: className
						isMeta: true
						inPackageNamed: projectName , '-Core' ])
		equals:
			'  Could not repair missing loaded method: ' , className
				, ' class>>one (No loaded class or loaded extension class found for '
				, className printString , ')' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodSessionMethodEnv0Error [
	"an unpackaged environment-0 session method is not adopted by the repair"

	self _assertRepairMissingLoadedMethodSessionMethodRefusedInEnvironment: 0
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodSessionMethodEnv1Error [
	"an unpackaged environment-1 session method of a class of an environment-0 package is not
		adopted by the repair, into the project's environment-1 package that extends the class"

	(RwMethodEnvironmentTest new _sessionMethodsSupportEnvironments)
		ifFalse: [ ^ self ].
	self _assertRepairMissingLoadedMethodSessionMethodRefusedInEnvironment: 1
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodShadowedBySessionMethodEnv0 [
	"an environment-0 method shadowed by a session method gets its loaded method back, and the
		session method does not take it"

	self _assertRepairMissingLoadedMethodShadowedBySessionMethodInEnvironment: 0
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodShadowedBySessionMethodEnv1 [
	"an environment-1 method shadowed by a session method gets its loaded method back, and the
		session method does not take it"

	(RwMethodEnvironmentTest new _sessionMethodsSupportEnvironments)
		ifFalse: [ ^ self ].
	self _assertRepairMissingLoadedMethodShadowedBySessionMethodInEnvironment: 1
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodShadowedNoPersistentMethodEnv0Error [
	"an environment-0 session method that shadows no persistent method of the loaded method is not
		given the loaded method by the repair"

	self _assertRepairMissingLoadedMethodShadowedNoPersistentMethodRefusedInEnvironment: 0
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedMethodShadowedNoPersistentMethodEnv1Error [
	"an environment-1 session method that shadows no persistent method of the loaded method is not
		given the loaded method by the repair"

	(RwMethodEnvironmentTest new _sessionMethodsSupportEnvironments)
		ifFalse: [ ^ self ].
	self _assertRepairMissingLoadedMethodShadowedNoPersistentMethodRefusedInEnvironment: 1
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairMissingLoadedNotIdenticalInBothEnvironments [
	"methods of one selector in environments 0 and 1, of two packages, each recompiled without
		telling Rowan, so that each has no loaded method and is not its loaded method's handle: the
		pair of audit details of each package is repaired with the method of that package's
		environment"

	| projectName theClass loadedMethods methods |
	projectName := 'UpgradeRepairNotIdenticalBoth'.
	theClass := self _loadUnpackagedExtensionProjectNamed: projectName.
	[ 
	loadedMethods := #(0 1)
		collect: [ :envId | (theClass compiledMethodAt: #'one' environmentId: envId) origin ].
	{(0 -> '-Ext0').
	(1 -> '-Env1')}
		do: [ :assoc | 
			theClass
				compileMethod: 'one ^' , (10 + assoc key) printString
				dictionaries: System myUserProfile symbolList
				category: ('*' , (projectName , assoc value) asLowercase) asSymbol
				intoMethodDict: nil
				intoCategories: nil
				environmentId: assoc key ].
	methods := #(0 1)
		collect: [ :envId | theClass compiledMethodAt: #'one' environmentId: envId ].
	self
		assert:
			((self _auditDetailsOf: projectName) collect: [ :each | each reason ]) asArray
				asSortedCollection asArray
		equals:
			#(#'methodsNotIdentical' #'methodsNotIdentical' #'missingLoadedMethod' #'missingLoadedMethod').
	self _upgradeRepairAuditOf: projectName.
	1 to: 2 do: [ :index | 
		self
			assert: (methods at: index) origin identical: (loadedMethods at: index);
			assert: (loadedMethods at: index) handle identical: (methods at: index) ].
	self
		assert: ((self _auditDetailsOf: projectName) collect: [ :each | each message ]) asArray
		equals: #() ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
UpgradeRowanV3Test >> testRepairNonIdenticalMethodNoLoadedClassError [
	"the repair of a nonidentical method of a class that the package neither defines nor extends
		stops with an error that names the method and the package"

	| projectName className |
	projectName := 'UpgradeRepairNotIdenticalNoClass'.
	className := projectName , 'One'.
	self _loadAuditProjectNamed: projectName.
	[ 
	self
		assert:
			(self
				_errorTextOf: [ 
					UpgradeRowanV3 new
						repairNonIdenticalMethodFor: className , ' >> one'
						inClassNamed: className
						isMeta: false
						inPackageNamed: projectName , '-Core' ])
		equals:
			'  Could not repair  nonidentical method: ' , className , '>>one for package '
				, projectName , '-Core (No loaded class or loaded extension class found for '
				, className printString , ' in package ' , projectName , '-Core)' ]
		ensure: [ (Rowan projectNamed: projectName) unload ]
]

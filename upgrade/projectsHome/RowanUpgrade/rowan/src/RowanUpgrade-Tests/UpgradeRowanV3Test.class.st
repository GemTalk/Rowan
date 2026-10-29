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
UpgradeRowanV3Test >> _auditDetailsOf: projectName [
	^ RwMethodEnvironmentTest new _auditDetailsOf: projectName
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

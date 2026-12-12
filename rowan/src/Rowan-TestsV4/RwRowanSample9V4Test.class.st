Class {
	#name : 'RwRowanSample9V4Test',
	#superclass : 'RwRowanSample9V3Test',
	#category : 'Rowan-TestsV4'
}

{ #category : 'private' }
RwRowanSample9V4Test class >> _gitPullSessionCacheKey [
	^ #'RowanSample9V4GitBranchDict'
]

{ #category : 'private' }
RwRowanSample9V4Test class >> _loadSpecSessionCacheKey [
	^ #'RowanSample9V4LoadSpecsDict'
]

{ #category : 'private' }
RwRowanSample9V4Test class >> _rowanSample9ProjectName [
	^ 'RowanSample9V4'
]

{ #category : 'testing' }
RwRowanSample9V4Test class >> shouldInheritSelectors [
  "Me and my subclasses inherit selectors"

  ^ true
]

{ #category : 'private' }
RwRowanSample9V4Test >> _rowanSampleProjectBaseName [
	"project base name"
	
	^ 'RowanSample9V4'
]

{ #category : 'private' }
RwRowanSample9V4Test >> _spec_0088_traitName [

	^ 'RowanSample9V4Trait1'
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue705 [
	"load Bridge, Child, Parent, Bridge, Parent, Child, Bridge sequentially"

	"https://github.com/GemTalk/Rowan/issues/705"

	| loadSpec projectName projectNames resolvedProject loadedProjects requiredProjectNames requiredProjectSet project  projectNamesMap |
	loadSpec := self _loadSpecNamed: 'spec_0069'.

	projectName := loadSpec projectName.
	requiredProjectNames :=  { 'RowanSample10V3' . 'RowanSample11' . 'RowanSample12'}.
	projectNames := {projectName }, requiredProjectNames.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].
	requiredProjectNames do: [:pn |
		(self _testRowanProjectsSandbox / pn ) ensureDeleteAll ].

	projectNamesMap := Dictionary new
		at: 'Bridge' put: {projectName . 'RowanSample11' . 'RowanSample12' };
		at: 'Child' put:  {projectName . 'RowanSample10V3' };
		at: 'Parent' put:  {projectName . 'RowanSample12' };
		yourself.

"resolve project from default load spec - prime the pump"
	resolvedProject := loadSpec resolveProject.

"resolve project based on Bridge load spec"
	loadSpec := RwSpecification fromFile: resolvedProject specsRoot / 'Bridge', 'ston'.
	loadSpec projectsHome:  self _testRowanProjectsSandbox.

	resolvedProject := loadSpec resolveProject.

"load Bridge component"
	loadedProjects := resolvedProject load.
	project := Rowan projectNamed: projectName.

"validate"
	self
		_standard_validate: resolvedProject
		loadedProjects: loadedProjects
		expectedProjectNames: (projectNamesMap at: 'Bridge').

"load and validate Child component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Child' 
		previousRequiredProjectNames: {'RowanSample11' . 'RowanSample12'} 
		projectNamesMap: projectNamesMap.

"load and validate Parent component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Parent' 
		previousRequiredProjectNames: {'RowanSample10V3'} 
		projectNamesMap: projectNamesMap.

"load and validate Bridge component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Bridge' 
		previousRequiredProjectNames: {'RowanSample12'} 
		projectNamesMap: projectNamesMap.

"load and validate Parent component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Parent' 
		previousRequiredProjectNames: {'RowanSample11' . 'RowanSample12'} 
		projectNamesMap: projectNamesMap.

"load and validate Child component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Child' 
		previousRequiredProjectNames: {'RowanSample12'} 
		projectNamesMap: projectNamesMap.

"load and validate Bridge component"
	self 
		_processIssue705: resolvedProject 
		componentNamed: 'Bridge' 
		previousRequiredProjectNames: {'RowanSample10V3'} 
		projectNamesMap: projectNamesMap.

"unload projects"
	requiredProjectSet := project requiredProjectSet.
	requiredProjectSet unload.

"validate"
	projectNames do: [:pn | 
		"all projects involved are expected to be unloaded"
		Rowan 
			projectNamed: pn 
			ifPresent: [:p | 
				self assert: false description: 'project ', pn printString, ' is still loaded'] ]
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_1 [
	"RwCompileErrorCompilingMethodsForNewClassVersionNotification should be signaled when inst var, class inst var and class var with references are removed ... standard Rowan definition based process"

	"https://github.com/dalehenrich/Rowan/issues/962"

	| definedProject packageName projectName package class1_def loadedProjects theClass1 ans1 methodErrors notificationHit |
	projectName := 'Issue_962'.
	packageName := projectName , '-Core'.

	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :proj | proj unload ].

	definedProject := (Rowan newV4ProjectNamed: projectName)
		projectsHome: '$ROWAN_PROJECTS_SANDBOX';
		gemstoneSetDefaultSymbolDictNameTo: 'UserGlobals';
		addLoadComponentNamed: 'Core';
		addPackagesNamed: {packageName} toComponentNamed: 'Core';
		packageConvention: 'Rowan';
		yourself.

	package := definedProject packageNamed: packageName.

	class1_def := package
		addClassNamed: projectName , 'Class1'
		super: 'Object'
		instvars: #('a' 'b' 'c')
		classinstvars: #('r' 's' 't')
		classvars: #('CVr' 'CVs' 'CVt')
		category: 'cat'
		comment: 'test class 1'.

	class1_def
		addInstanceMethod: 'i1 CVt := ''CVt (inst)''.  ^ CVt' protocol: 'test';
		addInstanceMethod: 'i2 c := ''c''.  ^ c' protocol: 'test';
		addClassMethod: 'i3 CVt := ''CVt (class)''.  ^ CVt' protocol: 'test';
		addClassMethod: 'i4 r := ''r (class)''.  ^ r' protocol: 'test';
		yourself.

	loadedProjects := definedProject resolveProject loadAsDefined.

	theClass1 := Rowan globalNamed: projectName , 'Class1'.

	ans1 := {
		(theClass1 new i1).
		(theClass1 new i2).
		(theClass1 i3).
		(theClass1 i4).
	}.

	definedProject := (loadedProjects projectNamed: projectName) defined.

	package := definedProject packageNamed: packageName.
	class1_def := package classDefinitionNamed: projectName , 'Class1'.	"
remove iv `r` and cv CVt`"
	class1_def
		instVarNames: #('a' 'b' );
		classInstVarNames: #( 's' 't');
		classVarNames: #('CVr' 'CVs') yourself.

	methodErrors := {}.
	notificationHit := false.
	[ definedProject load ]
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [ :ex | 
			| compileError methodClass sourceString |
			notificationHit := true.
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := compileError gsArguments at: 3.
			methodErrors
				add:
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true	"method compile error will be handled later" ].

	self assert: methodErrors size equals: 4
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_2 [
	"RwCompileErrorCompilingMethodsForNewClassVersionNotification should be signaled when inst var, class inst var and class var with references are removed. Use Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options: "

	"https://github.com/dalehenrich/Rowan/issues/962"

	| definedProject packageName projectName package class1_def loadedProjects theClass1 ans1 methodErrors |
	projectName := 'Issue_962'.
	packageName := projectName , '-Core'.

	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :proj | proj unload ].

	definedProject := (Rowan newV4ProjectNamed: projectName)
		projectsHome: '$ROWAN_PROJECTS_SANDBOX';
		gemstoneSetDefaultSymbolDictNameTo: 'UserGlobals';
		addLoadComponentNamed: 'Core';
		addPackagesNamed: {packageName} toComponentNamed: 'Core';
		packageConvention: 'Rowan';
		yourself.

	package := definedProject packageNamed: packageName.

	class1_def := package
		addClassNamed: projectName , 'Class1'
		super: 'Object'
		instvars: #('a' 'b' 'c')
		classinstvars: #('r' 's' 't')
		classvars: #('CVr' 'CVs' 'CVt')
		category: 'cat'
		comment: 'test class 1'.

	class1_def
		addInstanceMethod: 'i1 CVt := ''CVt (inst)''.  ^ CVt' protocol: 'test';
		addInstanceMethod: 'i2 c := ''c''.  ^ c' protocol: 'test';
		addClassMethod: 'i3 CVt := ''CVt (class)''.  ^ CVt' protocol: 'test';
		addClassMethod: 'i4 r := ''r (class)''.  ^ r' protocol: 'test';
		yourself.

	loadedProjects := definedProject resolveProject loadAsDefined.

	theClass1 := Rowan globalNamed: projectName , 'Class1'.

	ans1 := {
		(theClass1 new i1).
		(theClass1 new i2).
		(theClass1  i3).
		(theClass1  i4)
	}.

	methodErrors := {}.	"
remove iv `c` and cv CVt`"
	[  Object rwSubclass: projectName , 'Class1'
		instVarNames: #(   a b )
		classVars: #(CVr CVs)
		classInstVars: #( s t )
		poolDictionaries: #( )
		category: 'Core'
		packageName: packageName
		options: #().  ]
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [ :ex | 
			| compileError methodClass sourceString |
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := compileError gsArguments at: 3.
			methodErrors
				add:
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true	"method compile error will be handled later" ].
	self assert: methodErrors size equals: 4.
	self assert: (Rowan projectNamed: projectName) audit isEmpty
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_3 [
	"RwCompileErrorCompilingMethodsForNewClassVersionNotification should be signaled when inst var, class inst var and class var with references are removed. Use Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options:. Reproduction test case for internal bug 51495 ... Remove only a class var"

	"Internal bug 51495"

	| definedProject packageName projectName package class1_def loadedProjects theClass1 ans1 methodErrors |
	projectName := 'Issue_962'.
	packageName := projectName , '-Core'.

	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :proj | proj unload ].

	definedProject := (Rowan newV4ProjectNamed: projectName)
		projectsHome: '$ROWAN_PROJECTS_SANDBOX';
		gemstoneSetDefaultSymbolDictNameTo: 'UserGlobals';
		addLoadComponentNamed: 'Core';
		addPackagesNamed: {packageName} toComponentNamed: 'Core';
		packageConvention: 'Rowan';
		yourself.

	package := definedProject packageNamed: packageName.

	class1_def := package
		addClassNamed: projectName , 'Class1'
		super: 'Object'
		instvars: #('a' 'b' 'c')
		classinstvars: #('r' 's' 't')
		classvars: #('CVr' 'CVs' 'CVt')
		category: 'cat'
		comment: 'test class 1'.

	class1_def
		addInstanceMethod: 'i1 CVt := ''CVt (inst)''.  ^ CVt' protocol: 'test';
		addInstanceMethod: 'i2 c := ''c''.  ^ c' protocol: 'test';
		addClassMethod: 'i3 CVt := ''CVt (class)''.  ^ CVt' protocol: 'test';
		addClassMethod: 'i4 r := ''r (class)''.  ^ r' protocol: 'test';
		yourself.

	loadedProjects := definedProject resolveProject loadAsDefined.

	theClass1 := Rowan globalNamed: projectName , 'Class1'.

	ans1 := {
		(theClass1 new i1).
		(theClass1 new i2).
		(theClass1  i3).
		(theClass1  i4)
	}.

	methodErrors := {}.	"
remove cv CVt ONLY to reproduce 51495"
	[  Object rwSubclass: projectName , 'Class1'
		instVarNames: #(   a b c )
		classVars: #(CVr CVs)
		classInstVars: #(r s t )
		poolDictionaries: #( )
		category: 'Core'
		packageName: packageName
		options: #().  ]
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [ :ex | 
			| compileError methodClass sourceString |
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := compileError gsArguments at: 3.
			methodErrors
				add:
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true	"method compile error will be handled later" ].
	self assert: methodErrors size equals: 2.
	theClass1 := Rowan globalNamed: projectName , 'Class1'.
	self deny: (theClass1 includesSelector: #i1).
	self assert: (theClass1 includesSelector: #i2).
	self deny: (theClass1 class includesSelector: #i3).
	self assert: (theClass1 class includesSelector: #i4).
	self assert: (Rowan projectNamed: projectName) audit isEmpty
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_A [
	"notiication of method compilation errors, when new superclass instVar collides with temp var in subclass ... step A - clean load with no errors"

	"https://github.com/dalehenrich/Rowan/issues/962"

	| loadSpec projectName projectNames resolvedProject loadedProjects project packageName1 packageName2 className1  className2 audit  instances theClass  classes |
	loadSpec := self 
		_migrationLoadSpecNamed:  'spec_0034' 
		projectName: 'RowanSample9V4' 
		projectAlias: 'RowanSample9V4_NotificationOfCompileErrors' 
		gitUrl: 'https://github.com/dalehenrich/RowanSample9V4.git'.

	projectName := loadSpec projectName.
	projectNames := {projectName}.

	packageName1 := projectName , '-' , 'Core'.
	packageName2 := projectName , '-' , 'Tests'.
	className1 := projectName , 'Class1'.
	className2 := projectName , 'IdentityKeyValueDictionary'.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

	loadSpec repositoryRoot ensureDeleteAll.

"resolve project"
	resolvedProject := loadSpec resolveStrict.

"load project - migration_step_0"
	loadedProjects := resolvedProject load.
	
"validate"
	self assert: loadedProjects size = 1.
	project := loadedProjects projectNamed: projectName.
	self assert: (audit := project audit) isEmpty.
	
"checkout migration_step_1 branch; read and load - spec_0035"
	project checkout: 'spec_0035'.
	resolvedProject read; load.

	theClass := (GsSession currentSession objectNamed: 'CypressTestData') at: #'RowanSample9ClassA'.
	classes := Dictionary new.
	classes at: '1' put: theClass.
	instances := Dictionary new.
	instances at: '1' put: { 
		theClass new
			a: 'a';
			ivar1: 1;
			yourself }.
	
"checkout migration_step_2 branch; read and load - spec_0036"
	project checkout: 'spec_0036'.
	project asDefinition
		read;
		load.

	self assert: (audit := project audit) isEmpty.
	
	theClass := (GsSession currentSession objectNamed: 'CypressTestData') at: #'RowanSample9ClassA'.
	classes at: '2' put: theClass.
	instances at: '2' put: { 
		theClass new
			a: 'a';
			ivar1: 1;
			yourself }.

"checkout migration_step_3 branch; read and load - back to spec_0035 "
	project checkout: 'spec_0035'.
	project asDefinition
		read;
		load.

	self assert: (audit := project audit) isEmpty.
	
	theClass := (GsSession currentSession objectNamed: 'CypressTestData') at: #'RowanSample9ClassA'.
	classes at: '3' put: theClass.
	instances at: '3' put: { 
		theClass new
			a: 'a';
			ivar1: 1;
			yourself }
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_B [
	"notification of method compilation errors, when new superclass instVar collides with temp var in subclass ... step 2 - boom"

	"https://github.com/dalehenrich/Rowan/issues/962"

	| loadSpec projectName projectNames resolvedProject loadedProjects project packageName1 packageName2 className1  className2 audit  definedProject classDefinition compileErrorHit notificationHit notificationCount |
	loadSpec := self 
		_migrationLoadSpecNamed:  'spec_0035' 
		projectName: 'RowanSample9V4' 
		projectAlias: 'RowanSample9V4_NotificationOfCompileErrors' 
		gitUrl: 'https://github.com/dalehenrich/RowanSample9V4.git'.

	projectName := loadSpec projectName.
	projectNames := {projectName}.

	packageName1 := projectName , '-' , 'Core'.
	packageName2 := projectName , '-' , 'Tests'.
	className1 := projectName , 'Class1'.
	className2 := projectName , 'IdentityKeyValueDictionary'.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

	loadSpec repositoryRoot ensureDeleteAll.

"resolve project"
	resolvedProject := loadSpec resolveStrict.

"load project - migration_step_0"
	loadedProjects := resolvedProject load.
	
"validate"
	self assert: loadedProjects size = 1.
	project := loadedProjects projectNamed: projectName.
	self assert: (audit := project audit) isEmpty.
	
"step_1 ;  add a method to RowanSample9Classb that will cause compile error when spec_0036 is loaded"
	definedProject := project defined.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition 
		addInstanceMethodDefinition:
			(RwMethodDefinition newForSelector: 'boom' protocol: 'boom' source: 'boom | ivar2 | ivar2 := 1').
	definedProject  load. "should load cleanly"
"step_2;  checkout and load spec_0036 -- boom"
	project checkout: 'spec_0036'.
	definedProject := project defined read.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition addInstanceMethod: 'boom | ivar2 | ivar2 := 1'  protocol: 'boom'.
	compileErrorHit := notificationHit := false.
	notificationCount := 0.
	[
		[ definedProject  load ] 
			on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
			do: [:ex |  
				notificationHit := true.
				notificationCount := notificationCount + 1.
				ex resume:  false. "signal compile error" ]
		] on: CompileError do: [:ex | compileErrorHit  := true] .
	self assert: notificationHit description: 'expected notification not hit'.
	self assert: compileErrorHit description: 'expected compile error not hit'.
	self assert: notificationCount equals: 1.
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_C [
	"notification of method compilation errors, when new superclass instVar collides with temp var in subclass ... step 2 -  handle notifications"

	"https://github.com/dalehenrich/Rowan/issues/962"

	| loadSpec projectName projectNames resolvedProject loadedProjects project packageName1 packageName2 className1  className2 audit  definedProject classDefinition notificationHit replacementSource methodErrors theSource source methods_step_1 methods_step_2 theClass  |
	loadSpec := self 
		_migrationLoadSpecNamed:  'spec_0035' 
		projectName: 'RowanSample9V4' 
		projectAlias: 'RowanSample9V4_NotificationOfCompileErrors' 
		gitUrl: 'https://github.com/dalehenrich/RowanSample9V4.git'.

	projectName := loadSpec projectName.
	projectNames := {projectName}.

	packageName1 := projectName , '-' , 'Core'.
	packageName2 := projectName , '-' , 'Tests'.
	className1 := projectName , 'Class1'.
	className2 := projectName , 'IdentityKeyValueDictionary'.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

	loadSpec repositoryRoot ensureDeleteAll.

"resolve project"
	resolvedProject := loadSpec resolveStrict.

"load project - migration_step_0"
	loadedProjects := resolvedProject load.
	
"validate"
	self assert: loadedProjects size = 1.
	project := loadedProjects projectNamed: projectName.
	self assert: (audit := project audit) isEmpty.
	
"step_1 ;  add a method to RowanSample9ClassB that will cause compile error when spec_0036 is loaded"
	definedProject := project defined.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition 
		addInstanceMethodDefinition:
			(RwMethodDefinition newForSelector: 'boom' protocol: 'boom' source: 'boom | ivar2 | ivar2 := 1').
	definedProject  load. "should load cleanly"
	self assert: (audit := project audit) isEmpty.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	methods_step_1 := classDefinition instanceMethodDefinitions keys asArray.
"step_2;  checkout and load spec_0036 -- handle notification, collect method info, compile new method after load"
	project checkout: 'spec_0036'.
	theClass := Rowan globalNamed: classDefinition name.
	definedProject := project defined read.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition addInstanceMethod: 'xxx | xxx | xxx := 1'  protocol: 'no boom'.
	classDefinition addInstanceMethod: 'boom | ivar2 | ivar2 := 1'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_3 | ivar2 | ivar2 := 2'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_4 | ivar2 | ivar2 := 3'  protocol: 'boom'.
	notificationHit := false.
	methodErrors := {}.
	[ definedProject  load ] 
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [:ex |  
			| compileError methodClass sourceString  |
			notificationHit := true.
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := (compileError gsArguments at: 3) .
			methodErrors add: 
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true. "method compile error will be handled later"  ].
	methods_step_2 := classDefinition instanceMethodDefinitions keys asArray.
	self assert: notificationHit description: 'expected notification not hit'.
	self assert: (audit := project audit) isEmpty.
	replacementSource := '  "replacement source ... expected to compile without error"'.
	self assert: (methodErrors size= 3) description: 'Three compile errors expected'.
	source := {}.
	methodErrors do: [:ar |
		| selector |
		source add: (ar at: 1).
		source add: (ar at: 1) name.
		source add: (ar at: 2).
		selector :=  (ar at: 6).
		theSource := selector, replacementSource.
		source add: theSource.
		(ar at: 1) compileMethod: theSource category: 'boom' environmentId: 0].
	self assert: (audit := project audit) isEmpty.
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_D [
	"notification of method compilation errors, when using Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options: code path compiled in a regular method -- testIssue962_E uses an anonymous method and there are apparently differences in exception handling."

	"https://github.com/dalehenrich/Rowan/issues/962"

	| loadSpec projectName projectNames resolvedProject loadedProjects project packageName1 packageName2 className1  className2 audit  definedProject classDefinition notificationHit replacementSource methodErrors theSource source theClass  |
	loadSpec := self 
		_migrationLoadSpecNamed:  'spec_0035' 
		projectName: 'RowanSample9V4' 
		projectAlias: 'RowanSample9V4_NotificationOfCompileErrors' 
		gitUrl: 'https://github.com/dalehenrich/RowanSample9V4.git'.

	projectName := loadSpec projectName.
	projectNames := {projectName}.

	packageName1 := projectName , '-' , 'Core'.
	packageName2 := projectName , '-' , 'Tests'.
	className1 := projectName , 'Class1'.
	className2 := projectName , 'IdentityKeyValueDictionary'.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

	loadSpec repositoryRoot ensureDeleteAll.

"resolve project"
	resolvedProject := loadSpec resolveStrict.

"load project - migration_step_0"
	loadedProjects := resolvedProject load.
	
"validate"
	self assert: loadedProjects size = 1.
	project := loadedProjects projectNamed: projectName.
	self assert: (audit := project audit) isEmpty.
	
"step_1 ;  add a method to RowanSample9ClassB that will cause compile error when an iv is removed from the class using Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options:"
	definedProject := project defined.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition 
		addInstanceMethodDefinition:
			(RwMethodDefinition newForSelector: 'boom' protocol: 'boom' source: 'boom | ivar2 | ivar2 := 1').
	definedProject  load. "should load cleanly"
	self assert: (audit := project audit) isEmpty.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
"step_2;  add method to RowanSample9ClassB that will result in compile errors during  step_3: temp var that collides with instance variable ivar3 and we'll remove referenced instance variable ivar1"
	project checkout: 'spec_0036'.
	theClass := Rowan globalNamed: classDefinition name.
	definedProject := project defined read.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition addInstanceMethod: 'xxx | xxx | xxx := 1'  protocol: 'no boom'.
	classDefinition addInstanceMethod: 'boom | ivar3 | ivar3 := 1'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_3 | ivar3 | ivar3 := 2'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_4 | ivar3 | ivar3 := 3'  protocol: 'boom'.
	definedProject  load.
	self assert: (audit := project audit) isEmpty.	
"step_3;  add iv to  to RowanSample9Class to trigger compile errors in subclasses of RowanSample9Class"
	notificationHit := false.
	methodErrors := {}.
	[ Object rwSubclass: 'RowanSample9Class'
		instVarNames: #(  ivar0 ivar3)
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		category: 'RowanSample9V4-Core'
		options: #(). ] 
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [:ex |  
			| compileError methodClass sourceString  |
			notificationHit := true.
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := (compileError gsArguments at: 3) .
			methodErrors add: 
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true. "method compile error will be handled later"  ].
	self assert: notificationHit description: 'expected notification not hit'.
	self assert: (audit := project audit) isEmpty.
	replacementSource := '  "replacement source ... expected to compile without error"'.
	self assert: (methodErrors size= 7) description: 'Seven compile errors expected'.
	source := {}.
	methodErrors do: [:ar |
		| selector |
		source add: (ar at: 1).
		source add: (ar at: 1) name.
		source add: (ar at: 2).
		selector := (ar at: 6).
		theSource := ((selector asSymbol  keywords at: 1) endsWith: ':')
			ifTrue: [ selector, ' temp ', replacementSource ]
			ifFalse: [ selector, replacementSource ].
		source add: theSource.
		(ar at: 1) compileMethod: theSource category: 'boom' environmentId: 0].
	self assert: (audit := project audit) isEmpty.
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testIssue962_E [
	"notification of method compilation errors, when using Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options: code path ... compiled as an anonymous method -- testIssue962_D uses the same expression comiled in-line in the method  there are apparently differences in exception handling."

	"https://github.com/dalehenrich/Rowan/issues/962"

	| loadSpec projectName projectNames resolvedProject loadedProjects project packageName1 packageName2 className1  className2 audit  definedProject classDefinition notificationHit replacementSource methodErrors theSource source theClass classDefinitionString anonymousMethod |
	loadSpec := self 
		_migrationLoadSpecNamed:  'spec_0035' 
		projectName: 'RowanSample9V4' 
		projectAlias: 'RowanSample9V4_NotificationOfCompileErrors' 
		gitUrl: 'https://github.com/dalehenrich/RowanSample9V4.git'.

	projectName := loadSpec projectName.
	projectNames := {projectName}.

	packageName1 := projectName , '-' , 'Core'.
	packageName2 := projectName , '-' , 'Tests'.
	className1 := projectName , 'Class1'.
	className2 := projectName , 'IdentityKeyValueDictionary'.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

	loadSpec repositoryRoot ensureDeleteAll.

"resolve project"
	resolvedProject := loadSpec resolveStrict.

"load project - migration_step_0"
	loadedProjects := resolvedProject load.
	
"validate"
	self assert: loadedProjects size = 1.
	project := loadedProjects projectNamed: projectName.
	self assert: (audit := project audit) isEmpty.
	
"step_1 ;  add a method to RowanSample9ClassB that will cause compile error when an iv is removed from the class using Class>>rwSubclass:instVarNames:classVars:classInstVars:poolDictionaries:category:options:"
	definedProject := project defined.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition 
		addInstanceMethodDefinition:
			(RwMethodDefinition newForSelector: 'boom' protocol: 'boom' source: 'boom | ivar2 | ivar2 := 1').
	definedProject  load. "should load cleanly"
	self assert: (audit := project audit) isEmpty.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
"step_2;  add method to RowanSample9ClassB that will result in compile errors during  step_3: temp var that collides with instance variable ivar3 and we'll remove referenced instance variable ivar1"
	project checkout: 'spec_0036'.
	theClass := Rowan globalNamed: classDefinition name.
	definedProject := project defined read.
	classDefinition := (definedProject  packageNamed: 'RowanSample9V4-Core') classDefinitionNamed: 'RowanSample9ClassB'.
	classDefinition addInstanceMethod: 'xxx | xxx | xxx := 1'  protocol: 'no boom'.
	classDefinition addInstanceMethod: 'boom | ivar3 | ivar3 := 1'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_3 | ivar3 | ivar3 := 2'  protocol: 'boom'.
	classDefinition addInstanceMethod: 'boom_4 | ivar3 | ivar3 := 3'  protocol: 'boom'.
	definedProject  load.
	self assert: (audit := project audit) isEmpty.	
"step_3;  add iv to  to RowanSample9Class to trigger compile errors in subclasses of RowanSample9Class"
	notificationHit := false.
	methodErrors := {}.
	classDefinitionString := 'Object rwSubclass: ''RowanSample9Class''
		instVarNames: #(  ivar0 ivar3)
		classVars: #()
		classInstVars: #()
		poolDictionaries: #()
		category: ''RowanSample9V4-Core''
		options: #()'. 
	anonymousMethod := classDefinitionString _compileInContext: nil symbolList: Rowan image symbolList.
	[ anonymousMethod	_executeInContext: nil ] 
		on: RwCompileErrorCompilingMethodsForNewClassVersionNotification
		do: [:ex |  
			| compileError methodClass sourceString  |
			notificationHit := true.
			compileError := ex compileError.
			sourceString := compileError sourceString.
			methodClass := (compileError gsArguments at: 3) .
			methodErrors add: 
					{methodClass.
					sourceString.
					ex projectName.
					ex packageName.
					ex methodCategory.
					ex methodSelector }.
			ex resume: true. "method compile error will be handled later"  ]. 
	self assert: notificationHit description: 'expected notification not hit'.
	self assert: (audit := project audit) isEmpty.
	replacementSource := '  "replacement source ... expected to compile without error"'.
	self assert: (methodErrors size= 7) description: 'Seven compile errors expected'.
	source := {}.
	methodErrors do: [:ar |
		| selector |
		source add: (ar at: 1).
		source add: (ar at: 1) name.
		source add: (ar at: 2).
		selector := (ar at: 6).
		theSource := ((selector asSymbol  keywords at: 1) endsWith: ':')
			ifTrue: [ selector, ' temp ', replacementSource ]
			ifFalse: [ selector, replacementSource ].
		source add: theSource.
		(ar at: 1) compileMethod: theSource category: 'boom' environmentId: 0].
	self assert: (audit := project audit) isEmpty.
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testSpec_0084 [
	"spec_0084 should load cleanly in Rowan V4, category name can be nil ... for pharo compatibility (#983)"

	"https://github.com/GemTalk/Rowan/issues/783"
	"https://github.com/GemTalk/Rowan/issues/938"

	| loadSpec projectName projectNames loadSpecs loadedProjects trait1 class1 project audit  |
	loadSpec := self _loadSpecNamed: 'spec_0084'.

	projectName := loadSpec projectName.
	projectNames := {projectName }.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

"resolve project"
	loadSpecs := loadSpec resolve.

"load project"
	loadedProjects := loadSpecs load.
	project := loadedProjects projectNamed: projectName.

"validate"
	self assert: (audit := project audit) isEmpty.
	self
		_standard_validateLoadedProjects: loadedProjects
		expectedProjectNames: projectNames.

	trait1 := Rowan globalNamed: self _rowanSampleProjectBaseName, 'Trait1'.
	(ClassOrganizer new traits) includes: trait1.
	self assert: trait1 category equals:  nil.
	
	class1 :=  Rowan globalNamed: self _rowanSampleProjectBaseName, 'Class1'.
	self assert: class1 new iv1 equals: nil.
	self assert: (class1 categoryOfSelector: #iv1) equals: #'accessing'.
	self assert: (class1 categoryOfSelector: #cv1) equals: #'accessing'.
	self assert: (class1 class categoryOfSelector: #civ1) equals: #'accessing'.

"trait manipulation - change source"
	trait1 compile: 'iv1 ^ iv1 ifNil: [ 1 ]'.
	self assert: class1 new iv1 equals: 1.

	trait1 classTrait compile: 'cv1 ^ Cv1 ifNil: [ 2 ]'.
	self assert: class1 cv1 equals: 2.

	[ self assert: (audit := project audit) isEmpty ]
		on: RwAuditTraitMethodErrorNotification
		do: [:ex |
			(#( iv1 cv1) includes: ex selector)
				ifTrue: [
					"expected audit error, since we did change the trait directly ... don't signal audit error"
					ex resume: false ]
				ifFalse: [ ex pass ] ].

"trait manipulation - add selector"
	trait1 compile: 'summary ^ {iv1. Cv1. self class cv1 . self class civ1}'.
	self assert: class1 new summary equals: {nil . nil . 2 . nil}.

	trait1 classTrait compile: 'summary ^ {nil . Cv1 . self cv1 . self civ1}'.
	self assert: class1 summary equals: {nil. nil . 2 . nil}.

	[ self assert: (audit := project audit) isEmpty ]
		on: RwAuditTraitMethodErrorNotification
		do: [:ex |
			(#(summary iv1 cv1) includes: ex selector)
				ifTrue: [
					"expected audit error, since we did change the trait directly ... don't signal audit error"
					ex resume: false ]
				ifFalse: [ ex pass ] ].

"trait manipulation - remove selector"
	trait1 removeSelector: 'summary'.
	trait1 classTrait removeSelector: 'summary'.

	self should: [ class1 summary ] raise: 2010. "MNU"
	self should: [class1 new summary ] raise: 2010. "MNU"

	[ self assert: (audit := project audit) isEmpty ]
		on: RwAuditTraitMethodErrorNotification
		do: [:ex |
			(#(iv1 cv1) includes: ex selector)
				ifTrue: [
					"expected audit error, since we did change the trait directly ... don't signal audit error"
					ex resume: false ]
				ifFalse: [ ex pass ] ].

"remove trait from system"
	trait1 removeFromSystem.

"validate removal"
	self assert: (Rowan globalNamed: 'RowanSample9V3Trait1') equals: nil.
	self should: [class1 new iv1 ] raise: 2010. "MNU"
	self should: [class1  new cv1 ] raise: 2010. "MNU"
	self should: [class1 civ1 ] raise: 2010. "MNU"

	self assert: (audit := project audit) isEmpty not.
	self assert: audit size equals: 1.
	self assert: ((audit at: (self _rowanSampleProjectBaseName, '-Traits')) at: trait1 name) size equals: 1.
	self assert: (((audit at: (self _rowanSampleProjectBaseName, '-Traits')) at: trait1 name) at: 1) reason 
			equals: #missingGemStoneTraitForLoadedTrait
]

{ #category : 'tests' }
RwRowanSample9V4Test >> testSpec_0090 [
	"spec_0090 should load cleanly"

	"https://github.com/GemTalk/Rowan/issues/829"
	"https://github.com/GemTalk/Rowan/issues/959"

	| loadSpec projectName projectNames loadSpecs loadedProjects  project audit |
	loadSpec := self _loadSpecNamed: 'spec_0090'.

	projectName := loadSpec projectName.
	projectNames := {projectName }.

	projectNames do: [:pn | 
		(Rowan image loadedProjectNamed: pn ifAbsent: [  ])
			ifNotNil: [ :proj | Rowan image _removeLoadedProject: proj ] ].

"resolve project"
	loadSpecs := loadSpec resolve.

"load project"
	loadedProjects := loadSpecs load.
	project := loadedProjects projectNamed: projectName.

"validate"
	self assert: (audit := project audit) isEmpty.
	self
		_standard_validateLoadedProjects: loadedProjects
		expectedProjectNames: projectNames.
]

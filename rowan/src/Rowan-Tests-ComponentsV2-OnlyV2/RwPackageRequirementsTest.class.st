"
A package may name the packages it requires (RwPackageDefinition>>requires). A project answers its active packages in an order that follows those requirements (RwResolvedProjectV2>>packageNamesInRequiredOrder), and a load first checks them (RwResolvedProjectV2>>checkPackageRequirements): a cycle, a package that no component of the project lists and a package that was not read (its component is not active under the conditions it was read with) are errors, signalled before anything in the image is changed. The packages read are the packages ordered and loaded.
"
Class {
	#name : 'RwPackageRequirementsTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwPackageRequirementsTest >> _projectNamed: projectName requires: requiresDictionary [
	"a project with the packages P-A, P-B and P-C in an always-active component; requiresDictionary maps a package name to the Array of package names it requires"

	| resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		addLoadComponentNamed: 'Core';
		yourself.
	resolvedProject addPackagesNamed: #('P-A' 'P-B' 'P-C') toComponentNamed: 'Core'.
	requiresDictionary
		keysAndValuesDo: [ :packageName :requires | 
			(resolvedProject packageNamed: packageName) requires: requires ].
	resolvedProject resolveProject.
	^ resolvedProject
]

{ #category : 'private' }
RwPackageRequirementsTest >> _readProjectNamed: projectName [
	"a project written to disk, with the package P-A in an always-active Core component, and the package P-B, which
		P-A requires, in a subcomponent active only under the attribute 'optional'; answer it read back with the default
		conditional attributes, so P-B is not read"

	| projectsHome definedProject resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	projectsHome := self _testRowanProjectsSandbox.
	(projectsHome / projectName) ensureDeleteAll.
	definedProject := (Rowan newProjectNamed: projectName)
		projectsHome: projectsHome;
		gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName;
		repoType: #'disk';
		addLoadComponentNamed: 'Core';
		addPackagesNamed: #('P-A') toComponentNamed: 'Core';
		addSubcomponentNamed: 'Optional' condition: 'optional' comment: 'optional';
		addPackagesNamed: #('P-B') toComponentNamed: 'Optional';
		addComponentNamed: 'Optional' toComponentNamed: 'Core';
		yourself.
	(definedProject packageNamed: 'P-A') requires: #('P-B').
	resolvedProject := definedProject resolveProject.
	resolvedProject write.
	^ (Rowan
		projectFromUrl:
			'file:' , (resolvedProject specsRoot / projectName , 'ston') pathString
		projectsHome: projectsHome) _concreteProject
]

{ #category : 'private' }
RwPackageRequirementsTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testAttributesActivatingAnUnreadPackageNameIt [
	"the project's attributes now activate P-B, but the packages read do not include it: the check names the packages
		rather than failing to find P-B"

	| project description |
	project := self _readProjectNamed: 'PackageRequirementsAttributes'.
	project customConditionalAttributes: {'optional'}.
	description := [ project checkPackageRequirements.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'P-B') > 0;
		assert: (description indexOfSubCollection: 'requires') > 0;
		assert: (description indexOfSubCollection: 'not a package of the project') = 0
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testCycleIsAnError [
	| project description |
	project := self
		_projectNamed: 'PackageRequirementsCycle'
		requires:
			(Dictionary new
				at: 'P-A' put: #('P-B');
				at: 'P-B' put: #('P-A');
				yourself).
	description := [ project checkPackageRequirements.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'P-B') > 0.
	project := self
		_projectNamed: 'PackageRequirementsCycle'
		requires: (Dictionary new at: 'P-A' put: #('P-A'); yourself).
	description := [ project checkPackageRequirements.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testDuplicateRequirementIsHarmless [
	| project |
	project := self
		_projectNamed: 'PackageRequirementsDuplicate'
		requires: (Dictionary new at: 'P-A' put: #('P-B' 'P-B'); yourself).
	[ 
	self assert: project checkPackageRequirements identical: project.
	project load.
	self
		assert: (Rowan image loadedProjectNamed: 'PackageRequirementsDuplicate' ifAbsent: [  ])
		notNil ]
		ensure: [ self _unloadProjectNamed: 'PackageRequirementsDuplicate' ]
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testOrderFollowsRequires [
	| project |
	project := self
		_projectNamed: 'PackageRequirementsOrder'
		requires: (Dictionary new at: 'P-A' put: #('P-C'); yourself).
	self
		assert: project packageNamesInRequiredOrder
		equals: #('P-B' 'P-C' 'P-A')
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testOrderWithoutRequiresIsAlphabetical [
	| project |
	project := self
		_projectNamed: 'PackageRequirementsAlphabetical'
		requires: Dictionary new.
	self
		assert: project packageNamesInRequiredOrder
		equals: #('P-A' 'P-B' 'P-C')
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testReadRequiresStringIsAnError [
	"a package.st whose requires is a String, not an Array, is refused with an error naming the package"

	| project description |
	project := self _readProjectNamed: 'PackageRequirementsReadString'.
	(project packagesRoot / 'P-A' / 'package.st')
		ensureDelete;
		writeStreamDo: [ :stream | stream nextPutAll: 'Package { #name : ''P-A'', #requires : ''P-B'' }' ].
	description := [ project read.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'requires') > 0
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testReadRequiresSymbols [
	"a package.st may name the packages it requires as symbols, as Pharo writes them"

	| project |
	project := self _readProjectNamed: 'PackageRequirementsReadSymbols'.
	(project packagesRoot / 'P-A' / 'package.st')
		ensureDelete;
		writeStreamDo: [ :stream | stream nextPutAll: 'Package { #name : #''P-A'', #requires : [ #''P-B'' ] }' ].
	project
		customConditionalAttributes: {'optional'};
		read.
	self
		assert:
			((project packageNamed: 'P-A') requires collect: [ :each | each class name ])
		equals: #(#'String').
	self assert: project checkPackageRequirements identical: project
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testReadWithMoreAttributesLoads [
	"a read with attributes the project does not record reads P-B; the load loads what was read, so P-A's requirement is met"

	| project |
	project := self _readProjectNamed: 'PackageRequirementsMoreAttributes'.
	project readProjectSet: {'optional'}.
	[ 
	project load.
	self
		assert:
			((Rowan image loadedProjectNamed: 'PackageRequirementsMoreAttributes' ifAbsent: [  ])
				ifNil: [ #() ]
				ifNotNil: [ :loadedProject | loadedProject packageNames asArray sort ])
		equals: #('P-A' 'P-B') ]
		ensure: [ self _unloadProjectNamed: 'PackageRequirementsMoreAttributes' ]
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testRequiredPackageNotActiveIsAnError [
	| project description |
	project := self _readProjectNamed: 'PackageRequirementsInactive'.
	description := [ project load.
	nil ] on: Error do: [ :ex | ex messageText ].
	[ 
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'P-B') > 0;
		assert: (description indexOfSubCollection: 'not a package of the project') = 0;
		assert:
			(Rowan image loadedProjectNamed: 'PackageRequirementsInactive' ifAbsent: [  ])
				isNil ]
		ensure: [ self _unloadProjectNamed: 'PackageRequirementsInactive' ]
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testRequiresStringIsAnError [
	"a String names one package, but is not an Array of names: it is refused, not taken a character at a time"

	| project description |
	project := self _projectNamed: 'PackageRequirementsString' requires: Dictionary new.
	description := [ (project packageNamed: 'P-A') requires: 'P-B'.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (project packageNamed: 'P-A') requires equals: #()
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testRequiresSymbolsAreNames [
	| project |
	project := self
		_projectNamed: 'PackageRequirementsSymbols'
		requires: (Dictionary new at: 'P-A' put: {#'P-C'}; yourself).
	self
		assert:
			((project packageNamed: 'P-A') requires collect: [ :each | each class name ])
		equals: #(#'String').
	self assert: project checkPackageRequirements identical: project.
	self
		assert: project packageNamesInRequiredOrder
		equals: #('P-B' 'P-C' 'P-A')
]

{ #category : 'tests' }
RwPackageRequirementsTest >> testUnknownPackageIsAnError [
	| project description |
	project := self
		_projectNamed: 'PackageRequirementsUnknown'
		requires: (Dictionary new at: 'P-A' put: #('P-Z'); yourself).
	description := [ project checkPackageRequirements.
	nil ] on: Error do: [ :ex | ex messageText ].
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'P-Z') > 0
]

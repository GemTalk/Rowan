"
A package may name the packages it requires (RwPackageDefinition>>requires). A project answers its active packages in an order that follows those requirements (RwResolvedProjectV2>>packageNamesInRequiredOrder), and a load first checks them (RwResolvedProjectV2>>checkPackageRequirements): a cycle, a package the project does not have and a package that is not active under the load's conditions are errors, signalled before anything in the image is changed.
"
Class {
	#name : 'RwPackageRequirementsTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwPackageRequirementsTest >> _projectNamed: projectName packageNames: packageNames inactivePackageNames: inactivePackageNames requires: requiresDictionary [
	"packageNames are in the always-active Core component, inactivePackageNames in a subcomponent whose condition does not match"

	| resolvedProject |
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :loadedProject | Rowan image _removeLoadedProject: loadedProject ].
	resolvedProject := RwResolvedProjectV2 new
		projectName: projectName;
		projectsHome: self _testRowanProjectsSandbox;
		addLoadComponentNamed: 'Core';
		yourself.
	resolvedProject addPackagesNamed: packageNames toComponentNamed: 'Core'.
	inactivePackageNames isEmpty
		ifFalse: [ 
			resolvedProject
				addSubcomponentNamed: 'Inactive' condition: 'noSuchAttribute';
				addComponentNamed: 'Inactive' toComponentNamed: 'Core';
				addPackagesNamed: inactivePackageNames toComponentNamed: 'Inactive' ].
	requiresDictionary
		keysAndValuesDo: [ :packageName :requires | 
			(resolvedProject packageNamed: packageName) requires: requires ].
	resolvedProject resolveProject.
	^ resolvedProject
]

{ #category : 'private' }
RwPackageRequirementsTest >> _projectNamed: projectName requires: requiresDictionary [
	"a project with the packages P-A, P-B and P-C in an always-active component; requiresDictionary maps a package name to the Array of package names it requires"

	^ self
		_projectNamed: projectName
		packageNames: #('P-A' 'P-B' 'P-C')
		inactivePackageNames: #()
		requires: requiresDictionary
]

{ #category : 'private' }
RwPackageRequirementsTest >> _unloadProjectNamed: projectName [
	(Rowan image loadedProjectNamed: projectName ifAbsent: [  ])
		ifNotNil: [ :ignored | (Rowan projectNamed: projectName) unload ]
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
RwPackageRequirementsTest >> testRequiredPackageNotActiveIsAnError [
	| project description |
	project := self
		_projectNamed: 'PackageRequirementsInactive'
		packageNames: #('P-A')
		inactivePackageNames: #('P-B')
		requires: (Dictionary new at: 'P-A' put: #('P-B'); yourself).
	description := [ project load.
	nil ] on: Error do: [ :ex | ex messageText ].
	[ 
	self
		assert: description notNil;
		assert: (description indexOfSubCollection: 'P-A') > 0;
		assert: (description indexOfSubCollection: 'P-B') > 0;
		assert:
			(Rowan image loadedProjectNamed: 'PackageRequirementsInactive' ifAbsent: [  ])
				isNil ]
		ensure: [ self _unloadProjectNamed: 'PackageRequirementsInactive' ]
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

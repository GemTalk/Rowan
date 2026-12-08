"
Tests for RwDependencyLoadSpecBuilder, against a checkout written to the test sandbox (plain files; no git is needed to build a load spec). The checkout holds a project Lib whose specs directory has its default load spec Lib.ston and another, Standalone.ston.
"
Class {
	#name : 'RwDependencyLoadSpecBuilderTest',
	#superclass : 'TestCase',
	#instVars : [
		'checkout',
		'pin'
	],
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwDependencyLoadSpecBuilderTest >> errorDescriptionOf: aBlock [
	"Answer the description of the Error aBlock signals; fail if it signals none"

	aBlock on: Error do: [ :ex | ^ ex description ].
	self assert: false description: 'Expected an Error'

]

{ #category : 'private' }
RwDependencyLoadSpecBuilderTest >> loadSpecFor: referenceString [

	^ RwDependencyLoadSpecBuilder new
		loadSpecFor: pin
		reference: (RwComponentDependencyReference fromString: referenceString)
		checkout: checkout

]

{ #category : 'running' }
RwDependencyLoadSpecBuilderTest >> setUp [

	super setUp.
	checkout := RwAbstractV2Test _testRowanProjectsSandbox / 'RwDependencyLoadSpecBuilderTest' / 'checkouts' / 'lib-0123456789ab'.
	checkout parent parent ensureDeleteAll.
	(checkout / 'rowan' / 'specs') ensureCreateDirectory.
	self
		write:
			'RwProjectSpecificationV2 {
	#specName : ''project'',
	#projectSpecPath : ''rowan'',
	#componentsPath : ''rowan/components'',
	#packagesPath : ''rowan/src'',
	#projectsPath : ''rowan/projects'',
	#specsPath : ''rowan/specs'',
	#packageFormat : ''tonel''
}'
		to: checkout / 'rowan' / 'project.ston'.
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Lib'',
	#projectName : ''Lib'',
	#gitUrl : ''https://example.com/acme/lib.git'',
	#revision : ''main'',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Core'', ''Extra'' ],
	#customConditionalAttributes : [ ''libAttribute'' ],
	#platformProperties : {
		''gemstone'' : {
			''allusers'' : {
				#defaultSymbolDictName : ''LibGlobals'',
				#defaultUseSessionMethodsForExtensions : true
			}
		}
	}
}'
		to: checkout / 'rowan' / 'specs' / 'Lib.ston'.
	self
		write:
			'RwLoadSpecificationV2 {
	#specName : ''Standalone'',
	#projectName : ''Lib'',
	#gitUrl : ''https://example.com/acme/lib.git'',
	#revision : ''main'',
	#projectSpecFile : ''rowan/project.ston'',
	#componentNames : [ ''Standalone'' ]
}'
		to: checkout / 'rowan' / 'specs' / 'Standalone.ston'.
	pin := RwDependencyPin
		fromSpec:
			(Dictionary new
				at: #identity put: 'lib';
				at: #url put: '/remotes/lib.git';
				at: #version put: '1.0.0';
				at: #commit put: '0123456789abcdef0123456789abcdef01234567';
				yourself)

]

{ #category : 'running' }
RwDependencyLoadSpecBuilderTest >> tearDown [

	checkout ifNotNil: [ checkout parent parent ensureDeleteAll ].
	super tearDown

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testComponentReferenceOverridesComponentNames [

	self assert: (self loadSpecFor: 'lib/Core') componentNames asArray equals: #('Core').
	self assert: (self loadSpecFor: 'lib') componentNames asArray equals: #('Core' 'Extra')

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testDependencyKeepsItsOwnPlacement [
	"The top-level load spec places the top-level project only (see RwDependencyLoadTest >> testDependencyKeepsItsOwnPlacement): the dependency keeps its own platform properties"

	| loadSpec |
	loadSpec := self loadSpecFor: 'lib'.
	self assert: (loadSpec gemstoneDefaultSymbolDictNameForUser: 'allusers') equals: 'LibGlobals'.
	self assert: (loadSpec gemstoneDefaultUseSessionMethodsForExtensionsForUser: 'allusers')

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testLoadSpecNameChoosesAnotherSpec [

	| loadSpec |
	loadSpec := RwDependencyLoadSpecBuilder new
		loadSpecFor: pin
		reference: (RwComponentDependencyReference fromString: 'lib')
		checkout: checkout
		loadSpecName: 'Standalone'.
	self assert: loadSpec specName equals: 'Standalone'.
	self assert: loadSpec componentNames asArray equals: #('Standalone')

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testLocalPinUsesTheDirectoryAsItIs [
	"A #localPath dependency is loaded from its directory as it is: a disk url, with no git url or revision to check out"

	| loadSpec |
	pin := RwDependencyPin
		fromSpec:
			(Dictionary new
				at: #identity put: 'lib';
				at: #localPath put: '../lib';
				yourself).
	loadSpec := self loadSpecFor: 'lib'.
	self assert: loadSpec gitUrl isNil.
	self assert: loadSpec revision isNil.
	self assert: loadSpec diskUrl equals: 'file:' , checkout pathString.
	self assert: loadSpec repositoryRoot pathString equals: checkout pathString

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testNoDefaultLoadSpecIsAnError [

	| description |
	(checkout / 'rowan' / 'specs' / 'Lib.ston') ensureDelete.
	description := self errorDescriptionOf: [ self loadSpecFor: 'lib' ].
	self assert: (description includesString: 'lib').
	self assert: (description includesString: 'load spec')

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testProjectLoadSpecLoadsTheDirectoryAsItIs [
	"A top-level project, given by its directory, is loaded from it as it is, by its default load spec"

	| loadSpec |
	loadSpec := RwDependencyLoadSpecBuilder new loadSpecForProjectIn: checkout.
	self assert: loadSpec specName equals: 'Lib'.
	self assert: loadSpec componentNames asArray equals: #('Core' 'Extra').
	self assert: loadSpec projectSpecFile equals: 'rowan/project.ston'.
	self assert: loadSpec gitUrl isNil.
	self assert: loadSpec revision isNil.
	self assert: loadSpec diskUrl equals: 'file:' , checkout pathString.
	self assert: loadSpec repositoryRoot pathString equals: checkout pathString.
	self assert: (loadSpec gemstoneDefaultSymbolDictNameForUser: 'allusers') equals: 'LibGlobals'

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testProjectWithoutDefaultLoadSpecIsAnError [
	"The error names the project's directory, not a dependency"

	| description |
	(checkout / 'rowan' / 'specs' / 'Lib.ston') ensureDelete.
	description := self errorDescriptionOf: [ RwDependencyLoadSpecBuilder new loadSpecForProjectIn: checkout ].
	self assert: (description includesString: checkout pathString).
	self assert: (description includesString: 'load spec').
	self deny: (description includesString: 'The dependency')

]

{ #category : 'tests' }
RwDependencyLoadSpecBuilderTest >> testStartsFromDefaultLoadSpec [

	| loadSpec |
	loadSpec := self loadSpecFor: 'lib'.
	self assert: loadSpec specName equals: 'Lib'.
	self assert: loadSpec projectName equals: 'Lib'.
	self assert: loadSpec projectSpecFile equals: 'rowan/project.ston'.
	self assert: loadSpec customConditionalAttributes asArray equals: #('libAttribute').
	self assert: loadSpec projectsHome pathString equals: checkout parent pathString.
	self assert: loadSpec projectAlias equals: checkout basename.
	self assert: loadSpec repositoryRoot pathString equals: checkout pathString.
	self assert: loadSpec gitUrl equals: '/remotes/lib.git'.
	self assert: loadSpec revision equals: pin commit.
	self assert: (loadSpec gemstoneDefaultSymbolDictNameForUser: 'allusers') equals: 'LibGlobals'

]

{ #category : 'private' }
RwDependencyLoadSpecBuilderTest >> write: aString to: aFileReference [

	aFileReference parent ensureCreateDirectory.
	aFileReference writeStreamDo: [ :stream | stream truncate; nextPutAll: aString ]

]

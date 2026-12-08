"
Tests for several top-level projects (applications) sharing one stone, with the fixtures of RwDependencyLoadTest: a second application, DepTestApp2, is written beside DepTestApp. Each loaded dependency records the applications that require it.
"
Class {
	#name : 'RwSharedStoneDependencyTest',
	#superclass : 'RwDependencyLoadTest',
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'testing' }
RwSharedStoneDependencyTest class >> shouldInheritSelectors [
	"The load tests run in RwDependencyLoadTest only"

	^ false

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> appDirectoryNamed: appName [

	^ sandbox / 'projects' / appName

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> load: appName [
	"Load the application appName with RwResolvedProjectV2>>load, answering its dependency source from the sandbox"

	^ self withSourceDo: [ (self loadSpecNamed: appName) resolveProject load ]

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> loadSpecNamed: appName [

	| loadSpec |
	loadSpec := RwLoadSpecificationV2 new
		projectName: appName;
		projectsHome: sandbox / 'projects';
		diskUrl: 'file:' , (self appDirectoryNamed: appName) pathString;
		componentNames: #('Core');
		yourself.
	loadSpec gemstoneSetDefaultSymbolDictNameTo: self _symbolDictionaryName.
	^ loadSpec

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> projectNames [
	"Unloaded in this order: the applications before their dependencies"

	^ #('DepTestApp' 'DepTestApp2' 'Lib' 'Base' 'Mcp')

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> requiredByOf: projectName [

	^ (Rowan image loadedProjectNamed: projectName) requiredBy

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> symbolDictionaryNameFor: projectName [

	projectName = 'DepTestApp2'
		ifTrue: [ ^ self _symbolDictionaryName ].
	^ super symbolDictionaryNameFor: projectName

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRequiredByRecorded [
	"Each loaded dependency records the applications that need it, directly or through another dependency"

	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self load: 'DepTestApp'.
	self assert: (self requiredByOf: 'Lib') asArray equals: #('DepTestApp').
	self assert: (self requiredByOf: 'Base') asArray equals: #('DepTestApp').
	self load: 'DepTestApp2'.
	self assert: (self requiredByOf: 'Lib') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'Base') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'DepTestApp') isEmpty

]

{ #category : 'tests' }
RwSharedStoneDependencyTest >> testRequiredByRecordedByOtherLoads [
	"RwLoadSpecificationV2>>resolve and RwResolvedProjectV2>>loadProjectSet read the project set other ways than #load"

	self
		writeApp: 'DepTestApp'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self
		writeApp: 'DepTestApp2'
		dependencies: '{ #url : ''' , (self remote: 'lib') , ''', #exact : ''1.0.0'' }'
		uses: #('lib').
	self withSourceDo: [ (self loadSpecNamed: 'DepTestApp') resolve load ].
	self withSourceDo: [ (self loadSpecNamed: 'DepTestApp2') resolveProject loadProjectSet ].
	self assert: (self requiredByOf: 'Lib') asArray sort equals: #('DepTestApp' 'DepTestApp2').
	self assert: (self requiredByOf: 'Base') asArray sort equals: #('DepTestApp' 'DepTestApp2')

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> withSourceDo: aBlock [
	"Evaluate aBlock, answering the dependency source from the sandbox to any load in it"

	^ aBlock
		on: RwDependencySourceNotification
		do: [ :notification |
			source projectRoot: notification projectRoot.
			notification resume: source ]

]

{ #category : 'private' }
RwSharedStoneDependencyTest >> writeApp: appName dependencies: dependenciesStringOrNil uses: references [
	"Write the application appName, declaring dependenciesStringOrNil (none when nil), with a Core component that uses references and a class named appName"

	| directory |
	directory := self appDirectoryNamed: appName.
	self
		writeProject: appName
		in: directory
		dependencies: dependenciesStringOrNil
		componentNames: #('Core').
	self
		writeComponent: 'Core'
		in: directory
		dependencies: references
		projectNames: #()
		packageNames: {(appName , '-Core')}.
	self writePackage: appName , '-Core' className: appName version: '1.0.0' in: directory

]

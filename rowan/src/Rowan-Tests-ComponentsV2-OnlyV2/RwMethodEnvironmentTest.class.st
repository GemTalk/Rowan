Class {
	#name : 'RwMethodEnvironmentTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests-ComponentsV2-OnlyV2'
}

{ #category : 'private' }
RwMethodEnvironmentTest >> _loadProjectNamed: projectName configuredBy: aBlock [
	"load a project built by aBlock; answer the loaded project"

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
	^ Rowan projectNamed: projectName
]

{ #category : 'tests' }
RwMethodEnvironmentTest >> testPackageMethodEnv [
	"methods in a package whose methodEnv is 1 are installed in environment 1, not environment 0"

	| projectName project baseClass env1Class |
	projectName := 'MethodEnvPackage'.
	project := self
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
		ensure: [ project unload ]
]

Extension { #name : 'RwResolvedProjectV2' }

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultMethodEnv [
	^ self loadSpecification gemstoneDefaultMethodEnv
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultMethodEnvForUser: userId [
	^ self loadSpecification gemstoneDefaultMethodEnvForUser: userId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultSymbolDictName [
	^ self loadSpecification gemstoneDefaultSymbolDictName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultSymbolDictNameForUser: userId [
	^ self loadSpecification gemstoneDefaultSymbolDictNameForUser: userId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultUseSessionMethodsForExtensions [
	^ self loadSpecification gemstoneDefaultUseSessionMethodsForExtensions
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneDefaultUseSessionMethodsForExtensionsForUser: userId [
	^ self loadSpecification
		gemstoneDefaultUseSessionMethodsForExtensionsForUser:
			Rowan image currentUserId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneMethodEnvForPackageNamed: packageName [
	^ self
		gemstoneMethodEnvForPackageNamed: packageName
		forUser: Rowan image currentUserId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneMethodEnvForPackageNamed: packageName forUser: userId [
	| resolvedLoadComponents packagePropertiesMap |
	resolvedLoadComponents := self _projectComponents.
	packagePropertiesMap := resolvedLoadComponents
		gemstonePackagePropertyPropertyMapForPackageNamed: packageName
		forUser: userId
		ifAbsent: [ ^ self gemstoneDefaultMethodEnvForUser: userId ].
	^ (packagePropertiesMap
		at: packageName
		ifAbsent: [ ^ self gemstoneDefaultMethodEnvForUser: userId ])
		at: 'methodEnv'
		ifAbsent: [ ^ self gemstoneDefaultMethodEnvForUser: userId ]
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultMethodEnvForUser: userId to: env [
	self loadSpecification gemstoneSetDefaultMethodEnvForUser: userId to: env
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultMethodEnvTo: env [
	self loadSpecification gemstoneSetDefaultMethodEnvTo: env
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultSymbolDictNameForUser: userId to: symbolDictName [
	self loadSpecification gemstoneSetDefaultSymbolDictNameForUser: userId to: symbolDictName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultSymbolDictNameTo: symbolDictName [
	self loadSpecification gemstoneSetDefaultSymbolDictNameTo: symbolDictName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultUseSessionMethodsForExtensionsForUser: userId to: aBool [
	self loadSpecification
		gemstoneSetDefaultUseSessionMethodsForExtensionsForUser: userId
		to: aBool
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetDefaultUseSessionMethodsForExtensionsTo: aBool [
	self loadSpecification
		gemstoneSetDefaultUseSessionMethodsForExtensionsTo: aBool
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetMethodEnv: env forPackageNamed: packageName [
	self _projectComponents gemstoneSetMethodEnv: env forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetMethodEnvForUser: userId to: env forPackageNamed: packageName [
	self _projectComponents
		gemstoneSetMethodEnvForUser: userId
		to: env
		forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetShadowsGlobals: aBool forPackageNamed: packageName [
	"When true, the classes of the package are new globals in the package's own symbol dictionary:
		a class of the same name managed by another project, or unmanaged, in another symbol dictionary
		is shadowed, never taken over or adopted"

	self _projectComponents gemstoneSetShadowsGlobals: aBool forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetShadowsGlobalsForUser: userId to: aBool forPackageNamed: packageName [
	self _projectComponents
		gemstoneSetShadowsGlobalsForUser: userId
		to: aBool
		forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetSymbolDictName: symbolDictName forPackageNamed: packageName [
	self _projectComponents gemstoneSetSymbolDictName: symbolDictName forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetSymbolDictNameForUser: userId to: symbolDictName forPackageNamed: packageName [
	self _projectComponents
		gemstoneSetSymbolDictNameForUser: userId
		to: symbolDictName
		forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetUseSessionMethodsForExtensions: aBool forPackageNamed: packageName [
	self _projectComponents
		gemstoneSetUseSessionMethodsForExtensions: aBool
		forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSetUseSessionMethodsForExtensionsForUser: userId to: aBool forPackageNamed: packageName [
	self _projectComponents
		gemstoneSetUseSessionMethodsForExtensionsForUser: userId
		to: aBool
		forPackageNamed: packageName
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneShadowsGlobalsForPackageNamed: packageName [
	^ self
		gemstoneShadowsGlobalsForPackageNamed: packageName
		forUser: Rowan image currentUserId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneShadowsGlobalsForPackageNamed: packageName forUser: userId [
	"false unless the package's properties say otherwise; see gemstoneSetShadowsGlobals:forPackageNamed:"

	| packagePropertiesMap |
	packagePropertiesMap := self _projectComponents
		gemstonePackagePropertyPropertyMapForPackageNamed: packageName
		forUser: userId
		ifAbsent: [ ^ false ].
	^ (packagePropertiesMap at: packageName ifAbsent: [ ^ false ])
		at: 'shadowsGlobals'
		ifAbsent: [ false ]
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSymbolDictNameForPackageNamed: packageName [
	^ self
		gemstoneSymbolDictNameForPackageNamed: packageName
		forUser: Rowan image currentUserId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneSymbolDictNameForPackageNamed: packageName forUser: userId [
	| resolvedLoadComponents packagePropertiesMap |
	resolvedLoadComponents := self _projectComponents.
	packagePropertiesMap := resolvedLoadComponents
		gemstonePackagePropertyPropertyMapForPackageNamed: packageName
		forUser: userId
		ifAbsent: [ ^ self gemstoneDefaultSymbolDictNameForUser: userId ].
	^ (packagePropertiesMap
		at: packageName
		ifAbsent: [ ^ self gemstoneDefaultSymbolDictNameForUser: userId ])
		at: 'symbolDictName'
		ifAbsent: [ ^ self gemstoneDefaultSymbolDictNameForUser: userId ]
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneUseSessionMethodsForExtensionsForPackageNamed: packageName [
	^ self
		gemstoneUseSessionMethodsForExtensionsForPackageNamed: packageName
		forUser: Rowan image currentUserId
]

{ #category : '*rowan-gemstone-definitionsv2' }
RwResolvedProjectV2 >> gemstoneUseSessionMethodsForExtensionsForPackageNamed: packageName forUser: userId [
	| resolvedLoadComponents packagePropertiesMap |
	resolvedLoadComponents := self _projectComponents.
	packagePropertiesMap := resolvedLoadComponents
		gemstonePackagePropertyPropertyMapForPackageNamed: packageName
		forUser: userId
		ifAbsent: [ ^ self gemstoneDefaultUseSessionMethodsForExtensionsForUser: userId ].
	^ (packagePropertiesMap
		at: packageName
		ifAbsent: [ ^ self gemstoneDefaultUseSessionMethodsForExtensionsForUser: userId ])
		at: 'useSessionMethodsForExtensions'
		ifAbsent: [ ^ self gemstoneDefaultUseSessionMethodsForExtensionsForUser: userId ]
]

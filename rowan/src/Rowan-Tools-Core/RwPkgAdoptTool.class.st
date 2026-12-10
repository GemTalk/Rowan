Class {
	#name : 'RwPkgAdoptTool',
	#superclass : 'RwPackageTool',
	#category : 'Rowan-Tools-Core'
}

{ #category : 'private' }
RwPkgAdoptTool >> _methodEnvironmentIdOfPackageNamed: packageName [
	"the method environment of the package named <packageName>, whose methods are all in that
		environment"

	^ (Rowan image loadedPackageNamed: packageName) loadedProject
		gemstoneMethodEnvForPackageNamed: packageName
]

{ #category : 'private' }
RwPkgAdoptTool >> _refuseSessionMethod: methodSelector isMeta: isMeta inClass: theClass environmentId: envId [
	"signal an error if the method <methodSelector> of method environment <envId> of <theClass>, or
		of its class side if <isMeta>, is a session method. A session method is in a GsPackage, not
		in the class's persistent method dictionary, and the registry adopts a method into the
		persistent method dictionary, so an adoption would make it persistent"

	| theBehavior |
	theBehavior := isMeta
		ifTrue: [ theClass class ]
		ifFalse: [ theClass ].
	(theBehavior rwSessionMethodPackageAt: methodSelector environmentId: envId)
		ifNotNil: [ :gsPackage | 
			self
				error:
					'The method ' , theClass name asString printString
						,
							(isMeta
								ifTrue: [ ' class' ]
								ifFalse: [ '' ]) , '>>' , methodSelector asString
						, ' of method environment ' , envId printString
						, ' is a session method of the GsPackage ' , gsPackage name asString printString
						, ' and cannot be adopted' ]
]

{ #category : 'private' }
RwPkgAdoptTool >> _refuseSessionMethodsOf: theClass instanceSelectors: instanceSelectors classSelectors: classSelectors environmentId: envId [
	"signal an error if any of the methods of method environment <envId> of <theClass>, of
		<instanceSelectors> and of the class-side <classSelectors>, is a session method"

	instanceSelectors
		do: [ :methodSelector | 
			self
				_refuseSessionMethod: methodSelector
				isMeta: false
				inClass: theClass
				environmentId: envId ].
	classSelectors
		do: [ :methodSelector | 
			self
				_refuseSessionMethod: methodSelector
				isMeta: true
				inClass: theClass
				environmentId: envId ]
]

{ #category : 'private' }
RwPkgAdoptTool >> _symbolDictionaryOfPackageNamed: packageName [
	"the symbol dictionary that the package named <packageName> is loaded into: that of the registry
		holding its loaded package. Not the one its loaded project maps it to: during a load, the
		loaded project is still as it was before the load, and does not know a package the load adds"

	^ (Rowan image
		loadedRegistryForPackageNamed: packageName
		ifAbsent: [ self error: 'No loaded package named ' , packageName printString , ' found' ])
		_symbolDictionary
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClass: theClass classExtension: classExtension instanceSelectors: instanceSelectors classSelectors: classSelectors environmentId: envId intoPackageNamed: packageName [
	"adopt the methods for class named <className> and it's methods into the package named <packageName>, 
		if it is not a <classExtension>, adopt the class into the package as well. The methods are
		those of method environment <envId>, the package's method environment."

	"Ignore packaged instance and class methods"

	| loadedPackage loadedProject theSymbolDictionary registry theBehavior className |
	loadedPackage := Rowan image loadedPackageNamed: packageName.
	loadedProject := loadedPackage loadedProject.
	className := theClass name asString.

	theSymbolDictionary := self _symbolDictionaryOfPackageNamed: packageName.

	registry := theSymbolDictionary rowanSymbolDictionaryRegistry.

	"a session method would be made persistent: refuse the whole adoption, before anything is
		changed"
	self
		_refuseSessionMethodsOf: theClass
		instanceSelectors: instanceSelectors
		classSelectors: classSelectors
		environmentId: envId.

	classExtension
		ifFalse: [ 
			[ 
			(Rowan image
				validClassCategory: theClass category
				forLoadedPackage: loadedPackage)
				ifFalse: [ 
					(RwAdoptClassCategoryPackageConventionViolationErrorNotification
						classNamed: className
						classCategory: theClass category
						packageConvention: loadedProject packageConvention
						intoPackageNamed: packageName) signal.
					^ self	"if exception resumed then we'll skip the adopt operation for this class" ].
			registry
				addClassAssociation: (theSymbolDictionary associationAt: theClass name)
				forClass: theClass
				toPackageNamed: packageName ]
				on: RwExistingAssociationWithSameKeyNotification
				do: [ :ex | ex resume ] ].

	theBehavior := theClass.
	instanceSelectors
		do: [ :methodSelector | 
			| theCompiledMethod |
			"the method of the selector, not a transient alias (Unicode comparison mode)"
			theCompiledMethod := (theBehavior
				rwCompiledMethodAt: methodSelector
				environmentId: envId
				otherwise: nil)
				ifNil: [ 
					(RwAdoptMissingMethodErrorNotification
						method: methodSelector
						isMeta: false
						inClassNamed: className
						isClassExtension: classExtension
						intoPackageNamed: packageName) signal.	"skip adoption of this method"
					nil ].
			theCompiledMethod
				ifNotNil: [ 
					theCompiledMethod isFromTrait not
						ifTrue: [ 
							registry
								adoptCompiledMethod: theCompiledMethod
								classExtension: classExtension
								for: theBehavior
								protocol: (theBehavior rwCategoryOfSelector: methodSelector environmentId: envId)
								toPackageNamed: packageName ] ] ].

	theBehavior := theClass class.
	classSelectors
		do: [ :methodSelector | 
			| theCompiledMethod |
			"the method of the selector, not a transient alias (Unicode comparison mode)"
			theCompiledMethod := (theBehavior
				rwCompiledMethodAt: methodSelector
				environmentId: envId
				otherwise: nil)
				ifNil: [ 
					(RwAdoptMissingMethodErrorNotification
						method: methodSelector
						isMeta: true
						inClassNamed: className
						isClassExtension: classExtension
						intoPackageNamed: packageName) signal.	"skip adoption of this method"
					nil ].
			theCompiledMethod
				ifNotNil: [ 
					theCompiledMethod isFromTrait not
						ifTrue: [ 
							registry
								adoptCompiledMethod: theCompiledMethod
								classExtension: classExtension
								for: theBehavior
								protocol: (theBehavior rwCategoryOfSelector: methodSelector environmentId: envId)
								toPackageNamed: packageName ] ] ]
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClass: theClass classExtension: classExtension instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName [
	"adopt the methods for class named <className> and it's methods into the package named <packageName>, 
		if it is not a <classExtension>, adopt the class into the package as well. The methods are
		those of the package's method environment."

	^ self
		adoptClass: theClass
		classExtension: classExtension
		instanceSelectors: instanceSelectors
		classSelectors: classSelectors
		environmentId: (self _methodEnvironmentIdOfPackageNamed: packageName)
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClass: theClass intoPackageNamed: packageName [
	"adopt the class named <className> and it's methods, those of the package's method environment,
		into the package named <packageName>"

	"Ignore packaged instance and class methods"

	^ self
		adoptClass: theClass
		intoPackageNamed: packageName
		environmentId: (self _methodEnvironmentIdOfPackageNamed: packageName)
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClass: theClass intoPackageNamed: packageName environmentId: envId [
	"adopt the class named <className> and it's methods, those of method environment <envId>, the
		package's method environment, into the package named <packageName>. A load passes the
		environment that the definitions it loads give the package: the loaded project does not know
		it yet when the load adds the package"

	"Ignore packaged instance and class methods"

	^ self
		adoptClass: theClass
		classExtension: false
		instanceSelectors: (theClass selectorsForEnvironment: envId)
		classSelectors: (theClass class selectorsForEnvironment: envId)
		environmentId: envId
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClassExtension: theClass instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName [
	"adopt extension methods for the class named <className> into the package named <packageName>"

	^ self
		adoptClass: theClass
		classExtension: true
		instanceSelectors: instanceSelectors
		classSelectors: classSelectors
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClassExtensionNamed: className  instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName [

	"adopt extension methods for the class named <className> into the package named <packageName>"

	self 
		adoptClassNamed: className 
		classExtension: true 
		instanceSelectors: instanceSelectors 
		classSelectors: classSelectors 
		intoPackageNamed: packageName

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClassNamed: className classExtension: classExtension instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName [
	"adopt the methods for class named <className> and it's methods into the package named <packageName>, 
		if it is not a <classExtension>, adopt the class into the package as well."

	"Ignore packaged instance and class methods"

	| theClass theSymbolDictionary |
	theSymbolDictionary := self _symbolDictionaryOfPackageNamed: packageName.

	theClass := theSymbolDictionary
		at: className asSymbol
		ifAbsent: [ 
			(RwAdoptMissingClassErrorNotification
				classNamed: className
				isClassExtension: classExtension
				intoPackageNamed: packageName) signal.
			"if exception resumed then we'll skip the adopt operation for this class"
			^ self ].
	^ self adoptClass: theClass classExtension: classExtension instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClassNamed: className  instanceSelectors: instanceSelectors classSelectors: classSelectors intoPackageNamed: packageName [

	"adopt the class named <className> and it's methods into the package named <packageName>"

	"Ignore packaged instance and class methods"
	
	self 
		adoptClassNamed: className 
		classExtension: false 
		instanceSelectors: instanceSelectors 
		classSelectors: classSelectors 
		intoPackageNamed: packageName

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptClassNamed: className  intoPackageNamed: packageName [

	"adopt the class named <className> and it's methods, those of the package's method environment,
		into the package named <packageName>"

	"Ignore packaged instance and class methods"

	| theClass envId |

	theClass := Rowan globalNamed: className.
	envId := self _methodEnvironmentIdOfPackageNamed: packageName.
	self 
		adoptClassNamed: className 
		instanceSelectors: (theClass selectorsForEnvironment: envId) 
		classSelectors: (theClass class selectorsForEnvironment: envId) 
		intoPackageNamed: packageName

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptMethod: methodSelector inClassNamed: className isMeta: isMeta environmentId: envId intoPackageNamed: packageName [
	"adopt the method <methodSelector> of method environment <envId> in class named <className> into
		the package named <packageName>, in its own category"

	| theClass theBehavior protocolString |
	theClass := Rowan globalNamed: className.
	self
		_refuseSessionMethod: methodSelector
		isMeta: isMeta
		inClass: theClass
		environmentId: envId.
	theBehavior := isMeta
		ifTrue: [ theClass class ]
		ifFalse: [ theClass ].
	protocolString := (theBehavior
		rwCategoryOfSelector: methodSelector asSymbol
		environmentId: envId) asString.
	self
		adoptMethod: methodSelector
		protocol: protocolString
		inClassNamed: className
		isMeta: isMeta
		environmentId: envId
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptMethod: methodSelector inClassNamed: className  isMeta: isMeta intoPackageNamed: packageName [

	"adopt the method <methodSelector> in class named <className> and it's methods into the package named <packageName>"

	self
		adoptMethod: methodSelector
		inClassNamed: className
		isMeta: isMeta
		environmentId: 0
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptMethod: methodSelector protocol: protocolString inClassNamed: className isMeta: isMeta environmentId: envId intoPackageNamed: packageName [
	"adopt the method <methodSelector> of method environment <envId> in class named <className> into
		the package named <packageName>, whose method environment must be <envId>. move the method
		into protocol <protocolString>"

	| loadedPackage loadedProject packageEnvId theClass theSymbolDictionary registry theBehavior theCompiledMethod |
	loadedPackage := Rowan image loadedPackageNamed: packageName.
	loadedProject := loadedPackage loadedProject.

	(packageEnvId := loadedProject gemstoneMethodEnvForPackageNamed: packageName) = envId
		ifFalse: [
			self
				error:
					'The method ' , className printString , '>>' , methodSelector asString
						, ' of method environment ' , envId printString
						, ' cannot be adopted into the package ' , packageName printString
						, ' of method environment ' , packageEnvId printString ].

	theClass := Rowan globalNamed: className.
	theSymbolDictionary := self _symbolDictionaryOfPackageNamed: packageName.

	registry := theSymbolDictionary rowanSymbolDictionaryRegistry.

	theBehavior := isMeta
		ifTrue: [ theClass class ]
		ifFalse: [ theClass ].

	"the method of the selector, not a transient alias (Unicode comparison mode)"
	theCompiledMethod := theBehavior rwCompiledMethodAt: methodSelector environmentId: envId.

	theCompiledMethod rowanProjectName = Rowan unpackagedName
		ifFalse: [ 
			self
				error:
					'The method ' , className printString , '>>' , methodSelector asString
						, ' is already packaged ... no need to adopt' ].

	self
		_refuseSessionMethod: methodSelector
		isMeta: isMeta
		inClass: theClass
		environmentId: envId.

	theClass rowanPackageName ~= packageName
		ifTrue: [ 
			| theProtocolString |
			theProtocolString := protocolString.
			loadedProject packageConvention ~= 'Rowan'
				ifTrue: [ 
					"must fabricate a new protocolString if it does not match convention"
					(theProtocolString beginsWith: '*')
						ifFalse: [ theProtocolString := '*' , packageName asLowercase ] ].
			registry
				addExtensionCompiledMethod: theCompiledMethod
				for: theBehavior
				protocol: theProtocolString
				toPackageNamed: packageName ]
		ifFalse: [ 
			registry
				adoptCompiledMethod: theCompiledMethod
				classExtension: false
				for: theBehavior
				protocol: protocolString
				toPackageNamed: packageName ]
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptMethod: methodSelector protocol: protocolString inClassNamed: className isMeta: isMeta intoPackageNamed: packageName [
	"adopt the method <methodSelector> in class named <className> and it's methods into the package named <packageName>.
		move the method into protocol <protocolString> "

	self
		adoptMethod: methodSelector
		protocol: protocolString
		inClassNamed: className
		isMeta: isMeta
		environmentId: 0
		intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptSymbolDictionary: symbolDictionary intoPackageNamed: packageName [

	"create loaded classes in the loaded package <packageName> for the unpackaged classes in <symbolDictionary>"

	"a session method would be made persistent: refuse the whole adoption, before any class is
		adopted"
	self refuseSessionMethodsOfSymbolDictionary: symbolDictionary intoPackageNamed: packageName.
	symbolDictionary keysAndValuesDo: [:className :object |
		object isBehavior
			ifTrue: [ 
				object rowanPackageName = Rowan unpackagedName
					ifTrue: [ self adoptClassNamed: className asString intoPackageNamed: packageName ] ] ]
.

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptSymbolDictionaryNamed: symDictName intoPackageNamed: packageName [

	"create loaded classes in the loaded package <packageName> for the unpackaged classes in the symbol dictionary named <symDictName>"

	^ self adoptSymbolDictionary: (Rowan image symbolDictNamed: symDictName) intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptSymbolList: symbolList excluding: excludedSymbolDictionaries intoPackagesNamed: packageNameMap [

	"create loaded classes for the unpackaged classes in each of the symbol dictionaries in symbolList, except for those listed in
		<excludedSymbolDictionaries>. The loaded classes should be created in the package associated with the name of the symbol 
		dictionary in <packageNameMap>"

	"a session method would be made persistent: refuse the whole adoption, before any class is
		adopted"
	symbolList do: [:symbolDict |
		(excludedSymbolDictionaries includes: symbolDict)
			ifFalse: [ self refuseSessionMethodsOfSymbolDictionary: symbolDict intoPackageNamed: (packageNameMap at: symbolDict name asString) ] ].
	symbolList do: [:symbolDict |
		(excludedSymbolDictionaries includes: symbolDict)
			ifFalse: [ self adoptSymbolDictionary: symbolDict intoPackageNamed: (packageNameMap at: symbolDict name asString) ] ]

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptSymbolList: symbolList excludingSymbolDictsNamed: excludedSymbolDictionaryNames intoPackagesNamed: packageNameMap [

	"create loaded classes for the unpackaged classes in each of the symbol dictionaries in symbolList, except for those named in
		<excludedSymbolDictionaryNames>. The loaded classes should be created in the package associated with the name of the symbol 
		dictionary in <packageNameMap>"

	"a session method would be made persistent: refuse the whole adoption, before any class is
		adopted"
	symbolList do: [:symbolDict |
		| symDictName |
		symDictName := symbolDict name asString.
		(excludedSymbolDictionaryNames includes: symDictName)
			ifFalse: [ self refuseSessionMethodsOfSymbolDictionary: symbolDict intoPackageNamed: (packageNameMap at: symDictName) ] ].
	symbolList do: [:symbolDict |
		| symDictName |
		symDictName := symbolDict name asString.
		(excludedSymbolDictionaryNames includes: symDictName)
			ifFalse: [ self adoptSymbolDictionary: symbolDict intoPackageNamed: (packageNameMap at: symDictName) ] ]

]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptTrait: theTrait intoPackageNamed: packageName [
	"adopt the trait and all  of its methods for trait  into the package named <packageName>"

	"Ignore packaged instance and class methods"

	| loadedPackage loadedProject theSymbolDictionary registry traitName loadedTrait |
	loadedPackage := Rowan image loadedPackageNamed: packageName.
	loadedProject := loadedPackage loadedProject.
	traitName := theTrait name asString.

	theSymbolDictionary := self _symbolDictionaryOfPackageNamed: packageName.

	registry := theSymbolDictionary rowanSymbolDictionaryRegistry.

	[ 
	(Rowan image
		validClassCategory: theTrait category
		forLoadedPackage: loadedPackage)
		ifFalse: [ 
			(RwAdoptTraitCategoryPackageConventionViolationErrorNotification
				traitNamed: traitName
				traitCategory: theTrait category
				packageConvention: loadedProject packageConvention
				intoPackageNamed: packageName) signal.	"
			if exception resumed then we'll skip the adopt operation for this class"
			^ self ].
	loadedTrait := registry
		addTraitAssociation: (theSymbolDictionary associationAt: theTrait name)
		forTrait: theTrait
		toPackageNamed: packageName ]
		on: RwExistingAssociationWithSameKeyNotification
		do: [ :ex | ex resume ].	"
	adopt the method source for instance and class sides"
	{{theTrait.
	#'loadedMethodForTrait:source:protocol:'.
	#'addLoadedMethod:'}.
	{(theTrait classTrait).
	#'loadedClassMethodForTrait:source:protocol:'.
	#'addLoadedClassMethod:'}}
		do: [ :ar | 
			| trait sel1 sel2 |
			trait := ar at: 1.
			sel1 := ar at: 2.
			sel2 := ar at: 3.
			trait localSelectors
				do: [ :sel | 
					| src cat loadedMethod |
					src := trait sourceCodeAt: sel.
					cat := (trait categoryOfSelector: sel) asString.
					loadedMethod := RwGsLoadedSymbolDictTraitMethod
						perform: sel1
						withArguments:
							{trait.
							src.
							cat}.
					loadedTrait perform: sel2 with: loadedMethod ] ]
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> adoptTraitNamed: traitName intoPackageNamed: packageName [
	"adopt the trait n and it's methods into the package named <packageName>"

	| theTrait theSymbolDictionary |
	theSymbolDictionary := self _symbolDictionaryOfPackageNamed: packageName.

	theTrait := theSymbolDictionary
		at: traitName asSymbol
		ifAbsent: [ 
			((Globals at: #'RwAdoptMissingTraitErrorNotification')
				traitNamed: traitName
				intoPackageNamed: packageName) signal.	"
			if exception resumed then we'll skip the adopt operation for this trait"
			^ self ].
	^ self adoptTrait: theTrait intoPackageNamed: packageName
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> refuseSessionMethodsOfClass: theClass intoPackageNamed: packageName [
	"signal the error that adoptClass:intoPackageNamed: would, changing nothing, if any of the
		methods it would adopt -- those of the package's method environment -- is a session method"

	| envId |
	envId := self _methodEnvironmentIdOfPackageNamed: packageName.
	self
		_refuseSessionMethodsOf: theClass
		instanceSelectors: (theClass selectorsForEnvironment: envId)
		classSelectors: (theClass class selectorsForEnvironment: envId)
		environmentId: envId
]

{ #category : 'smalltalk api' }
RwPkgAdoptTool >> refuseSessionMethodsOfSymbolDictionary: symbolDictionary intoPackageNamed: packageName [
	"signal the error that adoptSymbolDictionary:intoPackageNamed: would, changing nothing, if any of
		the methods it would adopt is a session method"

	symbolDictionary
		keysAndValuesDo: [ :className :object | 
			(object isBehavior and: [ object rowanPackageName = Rowan unpackagedName ])
				ifTrue: [ self refuseSessionMethodsOfClass: object intoPackageNamed: packageName ] ]
]

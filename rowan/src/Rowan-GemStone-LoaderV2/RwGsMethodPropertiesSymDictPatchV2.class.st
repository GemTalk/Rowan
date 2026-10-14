Class {
	#name : 'RwGsMethodPropertiesSymDictPatchV2',
	#superclass : 'RwGsMethodPatchV2',
	#category : 'Rowan-GemStone-LoaderV2'
}

{ #category : 'private' }
RwGsMethodPropertiesSymDictPatchV2 >> _moveOutOfSessionMethods [
	"the method is a session method (moved here from a package that uses session methods); make it a
		persistent method in the new protocol"

	| sessionMethod loadedMethod cDict emptyProtocols protocolSymbol |
	self methodEnvironmentId == 0
		ifFalse: [ ^ self _moveOutOfSessionMethodsEnvironmentId: self methodEnvironmentId ].
	sessionMethod := GsPackagePolicy current removeMethodAt: selector for: behavior.
	sessionMethod
		ifNil: [
			^ self
				error:
					'Internal error -- no existing CompileMethod found for patched method.' ].
	loadedMethod := sessionMethod _origin.
	loadedMethod
		ifNil: [
			^ self
				error:
					'Internal error -- no existing LoadedMethod found for the compiledMethod.' ].
	GsPackagePolicy current removeSelector: selector fromCategoriesFor: behavior.
	cDict := (self symbolDictionaryRegistry homeSessionMethods
		methodAndCategoryDictionaryFor: behavior) at: 2.
	emptyProtocols := OrderedCollection new.
	cDict
		keysAndValuesDo: [ :protocol :selectors |
			selectors isEmpty
				ifTrue: [ emptyProtocols add: protocol ] ].
	emptyProtocols do: [ :protocol | cDict removeKey: protocol ].

	(behavior rwGuaranteePersistentMethodDictForEnv: 0) at: selector put: sessionMethod.
	RwGsSymbolDictionaryRegistry_ImplementationV2 _clearLookupCachesFor: behavior env: 0.
	protocolSymbol := self propertiesProtocolName asSymbol.
	(behavior includesCategory: protocolSymbol)
		ifFalse: [ behavior addCategory: protocolSymbol ].
	behavior _moveMethod: selector toCategory: protocolSymbol.
	sessionMethod _origin: loadedMethod.
	loadedMethod updateForProtocolChange
]

{ #category : 'private' }
RwGsMethodPropertiesSymDictPatchV2 >> _moveOutOfSessionMethodsEnvironmentId: envId [
	"the method is a session method of environment envId (moved here from a package that uses session
		methods); make it a persistent method in the new protocol. Remove it from whichever session method
		package holds it, then rebuild the session method lookup (removing by selector alone would also drop
		a same-named session method of another environment)"

	| sessionMethod loadedMethod protocolSymbol |
	GsPackagePolicy current
		packages_Do: [ :sessionMethods | 
			sessionMethod
				ifNil: [ 
					(sessionMethods removeMethodAt: selector for: behavior environmentId: envId)
						ifNotNil: [ :removed | 
							| cDict emptyProtocols |
							sessionMethod := removed.
							cDict := (sessionMethods methodAndCategoryDictionaryFor: behavior environmentId: envId)
								at: 2.
							emptyProtocols := OrderedCollection new.
							cDict
								keysAndValuesDo: [ :protocol :selectors | 
									selectors isEmpty
										ifTrue: [ emptyProtocols add: protocol ] ].
							emptyProtocols do: [ :protocol | cDict removeKey: protocol ] ] ] ].
	sessionMethod
		ifNil: [ 
			^ self
				error:
					'Internal error -- no existing CompileMethod found for patched method.' ].
	GsPackagePolicy current refreshSessionMethodDictionary.
	loadedMethod := sessionMethod _origin.
	loadedMethod
		ifNil: [ 
			^ self
				error:
					'Internal error -- no existing LoadedMethod found for the compiledMethod.' ].

	(behavior rwGuaranteePersistentMethodDictForEnv: envId) at: selector put: sessionMethod.
	RwGsSymbolDictionaryRegistry_ImplementationV2 _clearLookupCachesFor: behavior env: envId.
	protocolSymbol := self propertiesProtocolName asSymbol.
	(behavior includesCategory: protocolSymbol environmentId: envId)
		ifFalse: [ behavior addCategory: protocolSymbol environmentId: envId ].
	behavior moveMethod: selector toCategory: protocolSymbol environmentId: envId.
	sessionMethod _origin: loadedMethod.
	loadedMethod updateForProtocolChange
]

{ #category : 'installing' }
RwGsMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClasses: createdClasses andExistingClasses: tempSymbols [

	" update method protocol and update loadedMethod with new compiled method"

	| methodDictionary oldCompiledMethod |
	self primeBehaviorNewClasses: createdClasses andExistingClasses: tempSymbols.
	behavior
		ifNil: [ self error: 'Class ' , self className printString , ' not found.' ].

	methodDictionary := (behavior persistentMethodDictForEnv: 0 ) ifNil:[ Dictionary new ].
	selector := methodDefinition selector.
	oldCompiledMethod := methodDictionary
		at: selector
		ifAbsent: [ 
			self
				error:
					'Internal error -- no existing CompileMethod found for patched method.' ].

	self symbolDictionaryRegistry
		moveCompiledMethod: oldCompiledMethod
		toProtocol: self propertiesProtocolName
		implementationClass: RwGsSymbolDictionaryRegistry_ImplementationV2
]

{ #category : 'installing' }
RwGsMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClassesSymbolList: createdClasses andExistingClasses: tempSymbols [
	" update method protocol and update loadedMethod with new compiled method"

	| methodDictionary oldCompiledMethod |
	self
		primeBehaviorNewClassesSymbolList: createdClasses
		andExistingClasses: tempSymbols.
	behavior
		ifNil: [ self error: 'Class ' , self className printString , ' not found.' ].

	methodDictionary := (behavior persistentMethodDictForEnv: self methodEnvironmentId)
		ifNil: [ Dictionary new ].
	selector := methodDefinition selector.
	oldCompiledMethod := methodDictionary
		at: selector
		ifAbsent: [ ^ self _moveOutOfSessionMethods ].

	self symbolDictionaryRegistry
		moveCompiledMethod: oldCompiledMethod
		toProtocol: self propertiesProtocolName
		implementationClass: RwGsSymbolDictionaryRegistry_ImplementationV2
]

{ #category : 'initializers' }
RwGsMethodPropertiesSymDictPatchV2 >> isAnInitializer [

	"answer true if I represent a class initialization method"

	^ false

]

{ #category : 'initializers' }
RwGsMethodPropertiesSymDictPatchV2 >> runInitializer [
	"noop"
]

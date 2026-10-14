Class {
	#name : 'RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2',
	#superclass : 'RwGsMethodPropertiesSymDictPatchV2',
	#category : 'Rowan-GemStone-LoaderV2'
}

{ #category : 'private' }
RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2 >> _moveIntoSessionMethods: mDict catDict: cDict protocol: newProtocol [
	"the method is still in the persistent method dictionary; make it a session method in newProtocol"

	| envId persistentMethod loadedMethod |
	envId := self methodEnvironmentId.
	persistentMethod := (behavior persistentMethodDictForEnv: envId)
		ifNotNil: [ :methodDictionary | methodDictionary at: selector ifAbsent: [  ] ].
	persistentMethod
		ifNil: [ 
			^ self
				error:
					'Internal error -- no existing CompileMethod found for patched method.' ].
	loadedMethod := persistentMethod _origin.
	loadedMethod
		ifNil: [ 
			^ self
				error:
					'Internal error -- no existing LoadedMethod found for the persistentMethod.' ].
	behavior _removeUnPackagedSelector: selector asString environmentId: envId.
	mDict at: selector put: persistentMethod.
	(cDict at: newProtocol ifAbsent: [ cDict at: newProtocol put: SymbolSet new ])
		add: selector.
	RwGsSymbolDictionaryRegistry_ImplementationV2
		_updateSessionMethodLookupCacheFor: persistentMethod
		in: behavior
		environmentId: envId.
	persistentMethod _origin: loadedMethod.
	loadedMethod updateForProtocolChange
]

{ #category : 'installing' }
RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClasses: createdClasses andExistingClasses: tempSymbols [

	^ super installPropertiesPatchNewClasses: createdClasses andExistingClasses: tempSymbols

]

{ #category : 'installing' }
RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClassesSymbolList: createdClasses andExistingClasses: tempSymbols [
	"update the protocol of a session method extension; a method that is still persistent (moved here from a
		package that does not use session methods) becomes a session method"

	| dictsArray mDict cDict newProtocol emptyProtocols |
	self
		primeBehaviorNewClassesSymbolList: createdClasses
		andExistingClasses: tempSymbols.
	behavior
		ifNil: [ self error: 'Class ' , self className printString , ' not found.' ].
	selector := methodDefinition selector.
	dictsArray := RwGsSymbolDictionaryRegistry_ImplementationV2
		_sessionMethods: self symbolDictionaryRegistry homeSessionMethods
		methodAndCategoryDictionaryFor: behavior
		environmentId: self methodEnvironmentId.
	mDict := dictsArray at: 1.
	cDict := dictsArray at: 2.
	newProtocol := self propertiesProtocolName asSymbol.
	(mDict includesKey: selector)
		ifFalse: [ ^ self _moveIntoSessionMethods: mDict catDict: cDict protocol: newProtocol ].
	emptyProtocols := OrderedCollection new.
	cDict
		keysAndValuesDo: [ :protocol :selectors | 
			selectors remove: selector ifAbsent: [  ].
			selectors isEmpty
				ifTrue: [ emptyProtocols add: protocol ] ].
	emptyProtocols do: [ :protocol | cDict removeKey: protocol ].
	(cDict at: newProtocol ifAbsent: [ cDict at: newProtocol put: SymbolSet new ])
		add: selector.
	((mDict at: selector) _origin
		ifNil: [ 
			^ self
				error:
					'Internal error -- no existing LoadedMethod found for the compiledMethod.' ])
		updateForProtocolChange
]

Class {
	#name : 'RwGsMethodDeletionExtensionSessionMethodSymbolDictPatchV2',
	#superclass : 'RwGsMethodDeletionExtensionSymbolDictPatchV2',
	#category : 'Rowan-GemStone-LoaderV2'
}

{ #category : 'accessing' }
RwGsMethodDeletionExtensionSessionMethodSymbolDictPatchV2 >> compiledMethod [

	^ compiledMethod
		ifNil: [ 
			| dictsArray mDict |
			dictsArray := RwGsSymbolDictionaryRegistry_ImplementationV2
				_sessionMethods: self symbolDictionaryRegistry homeSessionMethods
				methodAndCategoryDictionaryFor: behavior
				environmentId: self methodEnvironmentId.
			mDict := dictsArray at: 1.
			selector := methodDefinition selector.
			compiledMethod := mDict
				at: selector
				ifAbsent: [ 
					self
						error:
							'internal error - compiled session method not present in method dictionary' ] ]
]

{ #category : 'deleting' }
RwGsMethodDeletionExtensionSessionMethodSymbolDictPatchV2 >> deleteMethodNewClassesSymbolList: createdClasses andExistingClasses: tempSymbols [
	"remove the session method from the home session methods of its environment, then rebuild the session
		method lookup (removing by selector alone would also drop a same-named session method of another environment)"

	| sessionMethod |
	self methodEnvironmentId == 0
		ifTrue: [ 
			"environment 0 keeps the original deletion"
			^ super
				deleteMethodNewClassesSymbolList: createdClasses
				andExistingClasses: tempSymbols ].
	self
		primeBehaviorNewClassesSymbolList: createdClasses
		andExistingClasses: tempSymbols.
	behavior
		ifNil: [ 
			"class is being deleted, nothing else to do"
			^ self ].
	sessionMethod := self compiledMethod.
	self symbolDictionaryRegistry homeSessionMethods
		removeMethodAt: sessionMethod selector
		for: behavior
		environmentId: self methodEnvironmentId.
	GsPackagePolicy current refreshSessionMethodDictionary.
	self symbolDictionaryRegistry
		_doDeleteCompiledMethodFromLoadedThings: sessionMethod
		for: behavior
		implementationClass: RwGsSymbolDictionaryRegistry_ImplementationV2
]

{ #category : 'accessing' }
RwGsMethodDeletionExtensionSessionMethodSymbolDictPatchV2 >> symbolDictionary [

	^self symbolDictionaryFor: self packageName
]

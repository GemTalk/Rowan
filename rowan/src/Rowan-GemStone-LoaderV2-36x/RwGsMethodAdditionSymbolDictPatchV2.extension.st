Extension { #name : 'RwGsMethodAdditionSymbolDictPatchV2' }

{ #category : '*rowan-gemstone-loaderv2-36x' }
RwGsMethodAdditionSymbolDictPatchV2 >> installMovedMethod: aClassMove newClassVersionPatch: newClassVersionPatch [
	"the receiver represents an existing method for a class with a new version that has moved to a new package"

	"the old method in the old class version must be removed from the loaded things in the new registry, since it was moved earlier, 
		then the regular installMethod should be performed --- new version requires that all methods be compiled"

	"https://github.com/dalehenrich/Rowan/issues/316"

	| theRegistry |
	theRegistry := (self
		symbolDictionaryFor: aClassMove packageAfter name
		projectDefinition: aClassMove projectAfter) rowanSymbolDictionaryRegistry.

	self releaseMethodOfOldClassVersion: newClassVersionPatch.

	theRegistry
		addNewCompiledMethod: compiledMethod
		for: behavior
		protocol: self propertiesProtocolName
		toPackageNamed: aClassMove packageAfter name
		implementationClass: RwGsSymbolDictionaryRegistry_ImplementationV2.
	selector := compiledMethod selector
]

Extension { #name : 'RwGsMethodExtensionSessionMethodSymbolDictPatchV2' }

{ #category : '*rowan-gemstone-loaderv2-36x' }
RwGsMethodExtensionSessionMethodSymbolDictPatchV2 >> installMovedMethod: aMethodMove newClassVersionPatch: newClassVersionPatch [
	"the receiver represents an existing session method for a class with a new version that has moved
		to a new package: as for a persistent method, the old version's method is no longer Rowan's,
		but the receiver is installed as a session method (behavior is already the new version, see
		primeBehaviorNewClassesSymbolList:andExistingClasses:)"

	self releaseMethodOfOldClassVersion: newClassVersionPatch.
	self installMethod
]

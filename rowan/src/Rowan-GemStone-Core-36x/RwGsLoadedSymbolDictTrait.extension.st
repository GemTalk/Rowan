Extension { #name : 'RwGsLoadedSymbolDictTrait' }

{ #category : '*rowan-gemstone-core-36x' }
RwGsLoadedSymbolDictTrait >> disownFromLoaded: registry [
	"remove the loaded instance and class methods. Iterate over copies, as each removal changes the
		dictionary"

	loadedInstanceMethods values
		do: [ :loadedInstanceMethod | self removeLoadedInstanceMethod: loadedInstanceMethod ].
	loadedClassMethods values
		do: [ :loadedClassMethod | self removeLoadedClassMethod: loadedClassMethod ].

	registry unregisterLoadedTrait: self forTrait: handle
]

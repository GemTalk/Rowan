Extension { #name : 'RwGsLoadedSymbolDictClassExtension' }

{ #category : '*rowan-gemstone-core-36x' }
RwGsLoadedSymbolDictClassExtension >> disownFromLoaded: registry [
	"remove the loaded instance and class methods; their compiled methods become unpackaged. Iterate
		over copies, as each removal changes the dictionary"

	| compiledMethod |
	loadedInstanceMethods values
		do: [ :loadedInstanceMethod | 
			self removeLoadedInstanceMethod: loadedInstanceMethod.
			compiledMethod := loadedInstanceMethod handle.
			compiledMethod _origin: nil ].
	loadedClassMethods values
		do: [ :loadedClassMethod | 
			self removeLoadedClassMethod: loadedClassMethod.
			compiledMethod := loadedClassMethod handle.
			compiledMethod _origin: nil ].

	registry unregisterLoadedClassExtension: self forClass: handle
]

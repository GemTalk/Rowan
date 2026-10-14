"
The MethodRegistry maps GsNMethods to LoadedMethods.
"
Class {
	#name : 'RwGsLoadedSymbolDictMethod',
	#superclass : 'RwLoadedMethod',
	#category : 'Rowan-GemStone-Core'
}

{ #category : 'instance creation' }
RwGsLoadedSymbolDictMethod class >> forMethod: aGsNMethod [

	| instance |
	instance := self newNamed: aGsNMethod selector.
	instance
		handle: aGsNMethod;
		updateFromHandle.
	^ instance
]

{ #category : 'private-updating' }
RwGsLoadedSymbolDictMethod >> _categoryOfHandle [
	"the category of my method in its own environment; the kernel only consults the session method
		categories for environment 0, so look in the session method packages for other environments"

	| theClass selector envId |
	theClass := handle inClass.
	selector := handle selector.
	envId := handle environmentId.
	(theClass categoryOfSelector: selector environmentId: envId)
		ifNotNil: [ :category | ^ category ].
	envId == 0
		ifTrue: [ ^ nil ].
	GsPackagePolicy currentOrNil
		ifNotNil: [ :policy | 
			policy
				packages_Do: [ :package | 
					(package sessionInfoFor: theClass environmentId: envId ifAbsent: [  ])
						ifNotNil: [ :sessionInfo | 
							(sessionInfo at: 2)
								keysAndValuesDo: [ :category :selectors | 
									(selectors includesIdentical: selector)
										ifTrue: [ ^ category ] ] ] ] ].
	^ nil
]

{ #category : 'private-updating' }
RwGsLoadedSymbolDictMethod >> handleClassDeletion [

	"The class to which I refer has been deleted, so I must unregister myself."

	self unpackageMethod
]

{ #category : 'accessing' }
RwGsLoadedSymbolDictMethod >> key [

	"Answer some token that will uniquely identify me relative to any other LoadedMethod in the same LoadedClass."

	^ name	"This is inadequate because the same selector can be defined in both class and metaclass?"
]

{ #category : 'printing' }
RwGsLoadedSymbolDictMethod >> printOn: aStream [

	super printOn: aStream.
	name
		ifNotNil: 
			[aStream
				space;
				nextPutAll: handle inClass printString, ' ( ', handle inClass asOop asString, ' )' ]
]

{ #category : 'accessing' }
RwGsLoadedSymbolDictMethod >> source [

	^handle sourceString copy
]

{ #category : 'private-updating' }
RwGsLoadedSymbolDictMethod >> unpackageMethod [

	"Remove the loaded method from the package structure - turn the method into an unpackaged method"

	Rowan image removeLoadedMethodForCompileMethod: handle
]

{ #category : 'private-updating' }
RwGsLoadedSymbolDictMethod >> updateForProtocolChange [
	"Check to see whether I'm in a different protocol. If I am, that could change which package I'm in and I need to update that."

	| oldProtocol newProtocol |
	oldProtocol := self propertyAt: #'protocol'.
	newProtocol := self _categoryOfHandle asString.

	"Must test for AbsentToken by identity, or a new protocol of '<absent>' would not  be detected."
	oldProtocol == AbsentToken | (oldProtocol ~= newProtocol)
		ifTrue: [	self propertyAt: #'protocol' put: newProtocol ]
]

{ #category : 'private-updating' }
RwGsLoadedSymbolDictMethod >> updateFromHandle [

	"update method properties: selector and protocol, and classIsMeta"

	self updateForProtocolChange.
	self propertyAt: #'selector' put: handle selector asSymbol.
	classIsMeta := handle inClass isMeta
]

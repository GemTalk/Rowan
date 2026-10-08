Class {
	#name : 'RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2',
	#superclass : 'RwGsMethodPropertiesSymDictPatchV2',
	#category : 'Rowan-GemStone-LoaderV2'
}

{ #category : 'installing' }
RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClasses: createdClasses andExistingClasses: tempSymbols [

	^ super installPropertiesPatchNewClasses: createdClasses andExistingClasses: tempSymbols

]

{ #category : 'installing' }
RwGsMethodExtensionSessionMethodPropertiesSymDictPatchV2 >> installPropertiesPatchNewClassesSymbolList: createdClasses andExistingClasses: tempSymbols [
	"update the protocol of a session method extension; a method that is still persistent is handled as before"

	| dictsArray mDict cDict newProtocol emptyProtocols |
	self
		primeBehaviorNewClassesSymbolList: createdClasses
		andExistingClasses: tempSymbols.
	behavior
		ifNil: [ self error: 'Class ' , self className printString , ' not found.' ].
	selector := methodDefinition selector.
	dictsArray := self symbolDictionaryRegistry homeSessionMethods
		methodAndCategoryDictionaryFor: behavior.
	mDict := dictsArray at: 1.
	cDict := dictsArray at: 2.
	(mDict includesKey: selector)
		ifFalse: [ 
			^ super
				installPropertiesPatchNewClassesSymbolList: createdClasses
				andExistingClasses: tempSymbols ].
	newProtocol := self propertiesProtocolName asSymbol.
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

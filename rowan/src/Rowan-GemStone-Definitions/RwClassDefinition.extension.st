Extension { #name : 'RwClassDefinition' }

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> _compareProperty: propertyKey propertyVaue: propertyValue againstBaseValue: baseValue [
	(#(#'_gsFileOffset' #'_gsFileName' #'commentStamp') includesIdentical: propertyKey)
		ifTrue: [ 
			"_gsFileOffset' '_gsFileName' 'commentStamp' are informational properties so any differences can be ignored "
			^ true ].
	propertyKey == #'comment'
		ifTrue: [ 
			((propertyValue isString and: [ baseValue isString ])
				ifTrue: [ propertyValue _unicodeEqual: baseValue ]
				ifFalse: [ propertyValue = baseValue ])
				ifTrue: [ ^ true ]
				ifFalse: [ 
					"empty or nil comments need to compare equal in GemStone"
					^ (propertyValue == nil or: [ propertyValue isEmpty ])
						and: [ baseValue == nil or: [ baseValue isEmpty ] ] ] ].
	propertyKey == #'classvars'
		ifTrue: [ 
			propertyValue = baseValue
				ifTrue: [ ^ true ]
				ifFalse: [ 
					"order is not relevant when comparing class vars"
					(propertyValue _isArray and: [ baseValue _isArray ])
						ifTrue: [ ^ propertyValue sort = baseValue sort ] ] ].
	^ super
		_compareProperty: propertyKey
		propertyVaue: propertyValue
		againstBaseValue: baseValue
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> _modificationForcingNewClassVersion [

	^ RwClassModificationForcingNewClassVersion
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> compareAgainstBaseForcingNewClassVersion: aDefinition [

	"all unchanged and unremoved methods need to be applied to the patch"

	| modification instanceMethodsModification classMethodsModification |
	modification := self _modificationForcingNewClassVersion
		before: aDefinition
		after: self.
	modification
		propertiesModification: (self comparePropertiesAgainstBase: aDefinition).
	instanceMethodsModification := self _methodsModificationClass
		extendedClassName: self key.
	classMethodsModification := self _methodsModificationClass
		extendedClassName: self key.
	self
		compareDictionary: instanceMethodDefinitions
		againstBaseDictionaryForNewClassVersion: aDefinition instanceMethodDefinitions
		into: instanceMethodsModification
		elementClass: self _methodDefinitionClass
		isMeta: false.
	self
		compareDictionary: classMethodDefinitions
		againstBaseDictionaryForNewClassVersion: aDefinition classMethodDefinitions
		into: classMethodsModification
		elementClass: self _methodDefinitionClass
		isMeta: true.
	modification
		instanceMethodsModification: instanceMethodsModification;
		classMethodsModification: classMethodsModification.
	^ modification
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_constraints [

	^self properties
				at: #'gs_constraints'
				ifAbsent: [ #() ]

]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_constraints: constraintsArray [

	(constraintsArray _isArray and: [ constraintsArray isEmpty not ])
		ifTrue: [ 
			self properties
				at: #'gs_constraints'
				put: constraintsArray ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_foreignKeys [

	^self properties
				at: #'gs_foreignKeys'
				ifAbsent: [ #() ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_foreignKeys: arrayOfAssociations [
	"preserve foreignKeys and write to disk"

	(arrayOfAssociations _isArray and: [ arrayOfAssociations isEmpty not ])
		ifTrue: [ self properties at: #'gs_foreignKeys' put: arrayOfAssociations ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_options [

	^self properties
				at: #'gs_options'
				ifAbsent: [ #() ]

]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_options: optionsArray [
	"preserver optionsArray order"

	(optionsArray _isArray and: [ optionsArray isEmpty not ])
		ifTrue: [ 
			self properties
				at: #'gs_options'
				put:
					(optionsArray collect: [ :each | each asString ]) asArray ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_reservedOop [

	^self properties
				at: #'gs_reservedoop'
				ifAbsent: [ '' ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_reservedOop: aString [
	aString isEmpty not
		ifTrue: [ self properties at: #'gs_reservedoop' put: aString ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_superclassDictionary [
	"The name of the symbol dictionary the superclass is bound in, when the superclass name alone
		would resolve to a different class of the same name earlier in the symbol list; nil otherwise."

	^ self properties at: #'gs_superclassdictionary' ifAbsent: [  ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_superclassDictionary: aSymbolDictionaryNameOrNil [
	aSymbolDictionaryNameOrNil
		ifNil: [ self properties removeKey: #'gs_superclassdictionary' ifAbsent: [  ] ]
		ifNotNil: [ :name | self properties at: #'gs_superclassdictionary' put: name asString ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_symbolDictionary [

	^ self properties
		at: #'gs_SymbolDictionary'
		ifAbsent: []

]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> gs_symbolDictionary: aSymbolDictionaryName [

	self properties
		at: #'gs_SymbolDictionary'
		put: aSymbolDictionaryName asString

]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> initializeAfter [
	"The names of the classes whose class-side initializers must run before this class's; empty when
		there are none."

	^ self properties at: #'initializeafter' ifAbsent: [ #() ]
]

{ #category : '*rowan-gemstone-definitions' }
RwClassDefinition >> initializeAfter: anArrayOfClassNames [
	"An empty array removes the property."

	anArrayOfClassNames isEmpty
		ifTrue: [ self properties removeKey: #'initializeafter' ifAbsent: [  ] ]
		ifFalse: [ 
			self properties
				at: #'initializeafter'
				put: (anArrayOfClassNames collect: [ :each | each asString ]) asArray ]
]

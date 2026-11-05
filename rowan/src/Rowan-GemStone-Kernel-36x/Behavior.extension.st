Extension { #name : 'Behavior' }

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwCategoryOfSelector: aSelector environmentId: envId [
	"Answer the category of the receiver's method for aSelector in environment envId, or nil.

	The kernel's categoryOfSelector:environmentId: consults the session-method categories only in
	environment 0, so for another environment look in the session-method packages as well, as
	rwMethodCategoriesEnvironmentId: does. Session methods outside environment 0 need kernel support
	added in GemStone 4.0."

	| selector |
	(self categoryOfSelector: aSelector environmentId: envId)
		ifNotNil: [ :category | ^ category ].
	(envId == 0
		or: [ (GsPackage canUnderstand: #'sessionInfoFor:environmentId:ifAbsent:') not ])
		ifTrue: [ ^ nil ].
	selector := Symbol _existingWithAll: aSelector.
	selector ifNil: [ ^ nil ].
	GsPackagePolicy currentOrNil
		ifNotNil: [ :policy | 
			policy
				packages_Do: [ :package | 
					(package sessionInfoFor: self environmentId: envId ifAbsent: [  ])
						ifNotNil: [ :sessionInfo | 
							(sessionInfo at: 2)
								keysAndValuesDo: [ :category :selectors | 
									(selectors includesIdentical: selector)
										ifTrue: [ ^ category ] ] ] ] ].
	^ nil
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwCompiledMethodAt: aSelector environmentId: envId [
	"Answer the receiver's method for aSelector in environment envId, as
		rwCompiledMethodAt:environmentId:otherwise: does; signal an error if there is none, as the
		kernel's compiledMethodAt:environmentId: does."

	^ (self rwCompiledMethodAt: aSelector environmentId: envId otherwise: nil)
		ifNil: [ self _error: #'rtErrKeyNotFound' args: {aSelector} ]
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwCompiledMethodAt: aSelector environmentId: envId otherwise: notFoundValue [
	"Answer the receiver's method for aSelector in environment envId, or notFoundValue.

	As the kernel's compiledMethodAt:environmentId:otherwise:, a session method in the transient
	method dictionary shadows the persistent method. Unlike it, a transient entry whose method has
	a different selector is an alias, not the method of aSelector: in Unicode comparison mode the
	string classes map #=, #<, #> and the _idxPrimCompare* selectors to their _unicode* methods.
	For an alias the method is the one in the persistent method dictionary."

	| selector methodDict |
	selector := Symbol _existingWithAll: aSelector.
	selector ifNil: [ ^ notFoundValue ].
	(methodDict := self transientMethodDictForEnv: envId)
		ifNotNil: [ 
			(methodDict at: selector otherwise: nil)
				ifNotNil: [ :method | 
					method selector == selector
						ifTrue: [ ^ method ] ] ].
	(methodDict := self persistentMethodDictForEnv: envId)
		ifNil: [ ^ notFoundValue ].
	^ methodDict at: selector otherwise: notFoundValue
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwMethodCategories [
	^ self _unifiedCategorys: 0
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwMethodCategoriesEnvironmentId: envId [
	"Answer the receiver's method categories in environment envId, as a dictionary of category ->
		selectors, the categories of session methods included.

	The kernel's _unifiedCategorys: adds the session-method categories only in environment 0, so
	for another environment add those of the session-method packages as well, as
	rwCategoryOfSelector:environmentId: does. Session methods outside environment 0 need kernel
	support added in GemStone 4.0."

	| categories |
	categories := self _unifiedCategorys: envId.
	(envId == 0
		or: [ (GsPackage canUnderstand: #'sessionInfoFor:environmentId:ifAbsent:') not ])
		ifTrue: [ ^ categories ].
	GsPackagePolicy currentOrNil
		ifNotNil: [ :policy | 
			policy
				packages_Do: [ :package | 
					(package sessionInfoFor: self environmentId: envId ifAbsent: [  ])
						ifNotNil: [ :sessionInfo | 
							(sessionInfo at: 2)
								keysAndValuesDo: [ :category :selectors | 
									| categorySelectors |
									"a copy: the set may be the receiver's own"
									categorySelectors := (categories at: category ifAbsent: [ SymbolSet new ]) copy.
									categorySelectors addAll: selectors.
									categories at: category put: categorySelectors ] ] ] ].
	^ categories
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwMethodEnvironmentIds [
	"Answer, in ascending order, the method environments in which the receiver has methods,
		persistent or session methods.

	Session methods outside environment 0 need kernel support added in GemStone 4.0; without it,
	only the environments of the persistent methods are answered."

	| envIds maxEnvId |
	envIds := IdentitySet new.
	maxEnvId := methDicts _isArray
		ifTrue: [ (methDicts size - 1) // 4 ]
		ifFalse: [ 0 ].
	0 to: maxEnvId do: [ :envId | 
		(self persistentMethodDictForEnv: envId)
			ifNotNil: [ :methodDict | 
				methodDict isEmpty
					ifFalse: [ envIds add: envId ] ] ].
	(GsPackage canUnderstand: #'_envAndMapDo:')
		ifTrue: [ 
			GsPackagePolicy currentOrNil
				ifNotNil: [ :policy | 
					policy
						packages_Do: [ :package | 
							package
								_envAndMapDo: [ :envId :classToInfoMap | 
									(classToInfoMap includesKey: self)
										ifTrue: [ envIds add: envId ] ].
							false ] ] ].
	^ envIds asSortedCollection asArray
]

{ #category : '*rowan-gemstone-kernel-36x' }
Behavior >> rwSessionMethodPackageAt: aSelector environmentId: envId [
	"Answer the GsPackage of the session method that is the receiver's method for aSelector in
		environment envId, the method rwCompiledMethodAt:environmentId:otherwise: answers; or nil,
		when that method is not a session method or there is none.

	As the kernel has it, a session method is in the method dictionaries of a GsPackage, not in the
	receiver's persistent method dictionary: those of the session's symbol list, and of the home
	symbol dictionary of the session methods. Session methods outside environment 0 need kernel
	support added in GemStone 4.0."

	| method selector policy symbolDictionaries |
	method := self rwCompiledMethodAt: aSelector environmentId: envId otherwise: nil.
	method ifNil: [ ^ nil ].
	selector := method selector.
	((self persistentMethodDictForEnv: envId)
		ifNil: [ false ]
		ifNotNil: [ :methodDict | (methodDict at: selector otherwise: nil) == method ])
		ifTrue: [ ^ nil ].
	(GsPackage canUnderstand: #'compiledMethodAt:for:environmentId:')
		ifFalse: [ 
			envId == 0
				ifFalse: [ ^ nil ] ].
	(policy := GsPackagePolicy currentOrNil) ifNil: [ ^ nil ].
	symbolDictionaries := OrderedCollection withAll: policy symbolList.
	policy homeSymbolDict
		ifNotNil: [ :homeSymbolDict | symbolDictionaries add: homeSymbolDict ].
	symbolDictionaries
		do: [ :symbolDictionary | 
			(symbolDictionary at: GsPackage globalName otherwise: nil)
				ifNotNil: [ :gsPackage | 
					((GsPackage canUnderstand: #'compiledMethodAt:for:environmentId:')
						ifTrue: [ gsPackage compiledMethodAt: selector for: self environmentId: envId ]
						ifFalse: [ gsPackage compiledMethodAt: selector for: self ]) == method
						ifTrue: [ ^ gsPackage ] ] ].
	^ nil
]

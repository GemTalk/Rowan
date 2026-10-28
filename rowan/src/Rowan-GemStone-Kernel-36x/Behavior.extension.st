Extension { #name : 'Behavior' }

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

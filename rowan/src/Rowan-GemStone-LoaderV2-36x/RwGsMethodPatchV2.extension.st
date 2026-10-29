Extension { #name : 'RwGsMethodPatchV2' }

{ #category : '*rowan-gemstone-loaderv2-36x' }
RwGsMethodPatchV2 >> releaseMethodOfOldClassVersion: newClassVersionPatch [
	"the receiver's method is installed in a new version of its class: the old version's method of
		the selector, in this method's environment, is no longer Rowan's"

	"https://github.com/dalehenrich/Rowan/issues/316"

	| oldClassVersion oldBehavior |
	oldClassVersion := newClassVersionPatch oldClassVersion.
	oldClassVersion ~~ newClassVersionPatch newClassVersion
		ifTrue: [ 
			"only do this work if we truly have a new class version"
			oldBehavior := self isMeta
				ifTrue: [ oldClassVersion class ]
				ifFalse: [ oldClassVersion ].
			"the old version's method of the selector in this method's environment, not a
				transient alias (Unicode comparison mode)"
			(oldBehavior
				rwCompiledMethodAt: self methodDefinition selector
				environmentId: compiledMethod environmentId
				otherwise: nil)
				ifNotNil: [ :oldCompiledMethod | 
					"new methods will not be in the old method dictionary"
					oldCompiledMethod _origin: nil ] ]
]

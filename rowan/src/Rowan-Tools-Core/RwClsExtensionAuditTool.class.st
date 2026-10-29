Class {
	#name : 'RwClsExtensionAuditTool',
	#superclass : 'RwClsCommonAuditTool',
	#category : 'Rowan-Tools-Core'
}

{ #category : 'private' }
RwClsExtensionAuditTool >> _methodEnvironmentIdOf: aLoadedClassExtension forBehavior: aBehavior [
	"the method environment of the extension's methods of aBehavior: a package's methods are all in
		one environment"

	(aBehavior isMeta
		ifTrue: [ aLoadedClassExtension loadedClassMethods ]
		ifFalse: [ aLoadedClassExtension loadedInstanceMethods ])
		do: [ :aLoadedMethod | 
			aLoadedMethod handle
				ifNotNil: [ :loadedHandle | ^ loadedHandle environmentId ] ].
	^ 0
]

{ #category : 'audit' }
RwClsExtensionAuditTool >> auditCompiledMethods: aLoadedClassExtension forClass: aClass [
	| categories |
	aLoadedClassExtension loadedProject packageConvention = 'RowanHybrid'
		ifTrue: [ 
			| extensionCategoryName |
			extensionCategoryName := aLoadedClassExtension loadedPackage asExtensionName.
			{aClass.
			(aClass class)}
				do: [ :aBehavior | 
					| envId categoryDict |
					"the categories of the environment of the extension's methods"
					envId := self
						_methodEnvironmentIdOf: aLoadedClassExtension
						forBehavior: aBehavior.
					categoryDict := aBehavior rwMethodCategoriesEnvironmentId: envId.
					categories := categoryDict
						ifNil: [ #() ]
						ifNotNil: [ :catDict | catDict keys ].
					(categories
						detect: [ :each | each asString equalsNoCase: extensionCategoryName ]
						ifNone: [  ])
						ifNotNil: [ :aCategory | 
							self
								auditRowanHybridCategory: aCategory
								forBehavior: aBehavior
								loadedClass: aLoadedClassExtension.
							aClass rowanPackageName = Rowan unpackagedName
								ifTrue: [ 
									"In an unpackaged class, we must audit the extension categories.
										Every selector in the extension category is expected to be be 
										packaged for RowanHybrid. Packaged class is covered by 
										RwNewClsAuditTool >> auditCompiledMethods:forClass:"
									(categoryDict at: aCategory)
										do: [ :aSelector | 
											self
												auditSelector: aSelector
												inCategory: aCategory
												forBehavior: aBehavior
												loadedClass: aLoadedClassExtension
												environmentId: envId ] ] ]
						ifNil: [ 
							(aBehavior isMeta
								ifTrue: [ aLoadedClassExtension loadedClassMethods ]
								ifFalse: [ aLoadedClassExtension loadedInstanceMethods ]) notEmpty
								ifTrue: [ 
									self theAuditDetails
										add:
											((RwAuditMethodCategoryDetail
												for: aLoadedClassExtension
												message:
													'Missing '
														,
															(aBehavior isMeta
																ifTrue: [ 'class' ]
																ifFalse: [ 'instance' ]) , ' method extension category named '
														, extensionCategoryName , ' for: ' , aLoadedClassExtension name)
												reason: #'missingExtensionCategory';
												category: extensionCategoryName;
												behavior: aBehavior;
												yourself) ] ] ] ]
		ifFalse: [ 
			aLoadedClassExtension loadedProject packageConvention = 'Rowan'
				ifTrue: [ 
					"extension methods may be inter-mixed with non-extension methods in the same category, so category-based audit is not useful
						but, we do want to make sure that empty loaded class extensions aren't floating around"
					aLoadedClassExtension isEmpty
						ifTrue: [ 
							self theAuditDetails
								add:
									(RwAuditClassDetail
										for: aLoadedClassExtension
										reason: #'emptyLoadedClassExtension'
										message:
											'The loaded class extension is empty for: ' , aLoadedClassExtension name) ] ]
				ifFalse: [ 
					aLoadedClassExtension loadedProject packageConvention = 'Monticello'
						ifTrue: [ 
							| extensionCategoryBase |
							extensionCategoryBase := '*', (aLoadedClassExtension loadedPackage
								 name asLowercase).
							{aClass.
							(aClass class)}
								do: [ :aBehavior | 
									| envId categoryDict |
									"the categories of the environment of the extension's methods"
									envId := self
										_methodEnvironmentIdOf: aLoadedClassExtension
										forBehavior: aBehavior.
									categoryDict := aBehavior rwMethodCategoriesEnvironmentId: envId.
									categories := categoryDict
										ifNil: [ #() ]
										ifNotNil: [ :catDict | catDict keys ].
									(categories
										detect: [ :each | each asString asLowercase beginsWith: extensionCategoryBase ]
										ifNone: [  ])
										ifNotNil: [ :aCategory | 
											self
												auditMonticelloCategory: aCategory
												forBehavior: aBehavior
												loadedClass: aLoadedClassExtension.
											aClass rowanPackageName = Rowan unpackagedName
												ifTrue: [ 
													"In an unpackaged class, we must audit the extension categories.
										Every selector in the extension category is expected to be be 
										packaged for Metacello. Packaged class is covered by 
										RwClsAuditTool >> auditCompiledMethods:forClass:"
													(categoryDict at: aCategory)
														do: [ :aSelector | 
															self
																auditSelector: aSelector
																inCategory: aCategory
																forBehavior: aBehavior
																loadedClass: aLoadedClassExtension
																environmentId: envId ] ] ]
										ifNil: [ 
											(aBehavior isMeta
												ifTrue: [ aLoadedClassExtension loadedClassMethods ]
												ifFalse: [ aLoadedClassExtension loadedInstanceMethods ]) notEmpty
												ifTrue: [ 
													self theAuditDetails
														add:
															((RwAuditMethodCategoryDetail
																for: aLoadedClassExtension
																message:
																	'Missing '
																		,
																			(aBehavior isMeta
																				ifTrue: [ 'class' ]
																				ifFalse: [ 'instance' ])
																		, ' method extension category named ' , extensionCategoryBase
																		, ' for: ' , aLoadedClassExtension name)
																reason: #'missingExtensionCategory';
																category: extensionCategoryBase;
																behavior: aBehavior;
																yourself) ] ] ] ]
						ifFalse: [ 
							self
								error:
									'Unknonwn package convention'
										, aLoadedClassExtension loadedProject packageConvention printString ] ] ]
]

{ #category : 'audit' }
RwClsExtensionAuditTool >> auditGlobalFor: aLoadedClassExtension [
	"answer true if there are no audit issues with the class"

	(Rowan globalNamed: aLoadedClassExtension name)
		ifNil: [ 
			self theAuditDetails
				add:
					(RwAuditClassDetail
						for: aLoadedClassExtension
						reason: #'missingGemStoneClassForLoadedClassExtension'
						message:
							' Class does not exists for loaded class extension: '
								, aLoadedClassExtension name).
			^ false ]
		ifNotNil: [ :theClass | 
			theClass == aLoadedClassExtension handle
				ifFalse: [ 
					"the loadedClassExtension is for a different version of the current class installed in symbol dictionaries"
					self theAuditDetails
						add:
							(RwAuditClassDetail
								for: aLoadedClassExtension
								reason: #'classesNotIdentical'
								message:
									'Installed class is not identical to the loaded class: '
										, aLoadedClassExtension name).
					^ false ] ].
	^ true
]

{ #category : 'audit' }
RwClsExtensionAuditTool >> auditLoadedClassProperties: aLoadedClassExtension forClass: aClass [
	"noop for loaded class extensions ... no properties to audit"
]

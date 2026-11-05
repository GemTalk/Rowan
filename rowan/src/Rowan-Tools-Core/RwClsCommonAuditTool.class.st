Class {
	#name : 'RwClsCommonAuditTool',
	#superclass : 'RwClassTool',
	#instVars : [
		'theAuditDetails'
	],
	#category : 'Rowan-Tools-Core'
}

{ #category : 'private' }
RwClsCommonAuditTool >> _methodEnvironmentIdOf: aLoadedClassOrExtension [
	"the method environment of the methods of aLoadedClassOrExtension: that of its package, whose
		methods are all in one environment"

	^ aLoadedClassOrExtension loadedProject
		gemstoneMethodEnvForPackageNamed: aLoadedClassOrExtension loadedPackage name
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditClass: aLoadedClassOrExtension [
	| aClass |
	(self auditGlobalFor: aLoadedClassOrExtension)
		ifTrue: [ 
			"audit class details, since there are no issues with the class itself"
			aClass := aLoadedClassOrExtension handle.
			self auditLoadedClassProperties: aLoadedClassOrExtension forClass: aClass.
			self auditCompiledMethods: aLoadedClassOrExtension forClass: aClass.
			aLoadedClassOrExtension
				loadedInstanceMethodsDo: [ :loadedProject :loadedPackage :loadedClass :aLoadedMethod | 
					self
						auditLoadedMethod: aLoadedMethod
						forBehavior: aClass
						loadedClass: loadedClass ]
				loadedClassMethodsDo: [ :loadedProject :loadedPackage :loadedClass :aLoadedMethod | 
					self
						auditLoadedMethod: aLoadedMethod
						forBehavior: aClass class
						loadedClass: loadedClass ] ].
	^ self theAuditDetails
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditCompiledMethods: aLoadedClassOrExtension forClass: aClass [
	self subclassResponsibility: #'auditCompiledMethods:forClass:'
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditLoadedMethod: aLoadedMethod forBehavior: aBehavior loadedClass: aLoadedClassOrExtension [
	"the method of the selector in the loaded method's own environment, not a transient alias
		(Unicode comparison mode)"

	| envId |
	envId := aLoadedMethod handle
		ifNil: [ 0 ]
		ifNotNil: [ :loadedHandle | loadedHandle environmentId ].
	(aBehavior
		rwCompiledMethodAt: aLoadedMethod name
		environmentId: envId
		otherwise: nil)
		ifNil: [ 
			self theAuditDetails
				add:
					((RwAuditMethodDetail
						for: aLoadedClassOrExtension
						message:
							'Missing compiled method: ' , aBehavior printString , '>>'
								, aLoadedMethod selector)
						reason: #'missingCompiledMethod';
						loadedMethod: aLoadedMethod;
						behavior: aBehavior;
						yourself) ]
		ifNotNil: [ :aMethod | 
			| expected actual |
			((expected := aLoadedMethod methodCategory)
				equalsNoCase:
					(actual := aBehavior rwCategoryOfSelector: aMethod selector environmentId: envId))
				ifFalse: [ 
					self theAuditDetails
						add:
							((RwAuditMethodDetail
								for: aLoadedClassOrExtension
								message:
									'Mismatched method category (expected: ' , expected printString , ' actual: '
										, actual printString , '): ' , aBehavior printString , '>>'
										, aLoadedMethod selector)
								reason: #'differentMethodCategory';
								loadedMethod: aLoadedMethod;
								method: aMethod;
								loadedCategory: actual;
								category: expected;
								behavior: aBehavior;
								yourself) ].
			aMethod == aLoadedMethod handle
				ifFalse: [ 
					aMethod isFromTrait
						ifFalse: [ 
							self theAuditDetails
								add:
									((RwAuditMethodDetail
										for: aLoadedClassOrExtension
										message:
											'Compiled method is not identical to loaded method: ' , aBehavior printString
												, '>>' , aLoadedMethod selector)
										reason: #'methodsNotIdentical';
										loadedMethod: aLoadedMethod;
										method: aMethod;
										behavior: aBehavior;
										yourself) ] ] ]
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditMonticelloCategory: category forBehavior: aBehavior loadedClass: aLoadedClass [
	| aPackage |
	"must be an extension. Do basic checks"
	aPackage := category copyFrom: 2 to: category size.
	(category notEmpty and: [ category first == $* ])
		ifTrue: [ 
			"must be an extension category. See if package exists"
			(aPackage asLowercase beginsWith: aBehavior rowanPackageName asLowercase)
				ifTrue: [ 
					"aLoadedClass name , ' #' , category asString -> 'Extension category name can not be same as class package' "
					self theAuditDetails
						add:
							((RwAuditMethodCategoryDetail
								for: aLoadedClass
								message:
									'For class (' , aBehavior printString , ') extension category name <' , category
										, '>  must not match class package name ('
										, aBehavior rowanPackageName , ').')
								reason: #'rowanMonticelloExtensionCategoryMatchesClassPackage';
								category: category;
								behavior: aBehavior;
								yourself) ] ]
		ifFalse: [ 
			aLoadedClass isLoadedClassExtension
				ifTrue: [ 
					self theAuditDetails
						add:
							((RwAuditMethodCategoryDetail
								for: aLoadedClass
								message:
									'For class (' , aBehavior printString , ') extension category name <' , category
										, '>  must begin with a `*`.')
								reason: #'rowanMonticelloExtensionCategoryFormatError';
								category: category;
								behavior: aBehavior;
								yourself) ] ]
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditRowanHybridCategory: category forBehavior: aBehavior loadedClass: aLoadedClass [
	| aPackage |
	"must be an extension. Do basic checks"
	aPackage := category copyFrom: 2 to: category size.
	(category notEmpty and: [ category first == $* ])
		ifTrue: [ 
			"must be an extension category. See if package exists"
			(aPackage asLowercase isEquivalent: aBehavior rowanPackageName asLowercase)
				ifTrue: [ 
					"aLoadedClass name , ' #' , category asString -> 'Extension category name can not be same as class package' "
					self theAuditDetails
						add:
							((RwAuditMethodCategoryDetail
								for: aLoadedClass
								message:
									'For class (' , aBehavior printString , ') extension category name <' , category
										, '>  must not match class package name ('
										, aBehavior rowanPackageName , ').')
								reason: #'rowanHybridExtensionCategoryMatchesClassPackage';
								category: category;
								behavior: aBehavior;
								yourself) ] ]
		ifFalse: [ 
			aLoadedClass isLoadedClassExtension
				ifTrue: [ 
					self theAuditDetails
						add:
							((RwAuditMethodCategoryDetail
								for: aLoadedClass
								message:
									'For class (' , aBehavior printString , ') extension category name <' , category
										, '>  must begin with a `*`.')
								reason: #'rowanHybridExtensionCategoryFormatError';
								category: category;
								behavior: aBehavior;
								yourself) ] ]
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditSelector: aSelector inCategory: category forBehavior: aBehavior loadedClass: aLoadedClass [
	"every method in a packaged class is expected to be packaged (i.e. have a loaded method)"

	^ self
		auditSelector: aSelector
		inCategory: category
		forBehavior: aBehavior
		loadedClass: aLoadedClass
		environmentId: 0
]

{ #category : 'audit' }
RwClsCommonAuditTool >> auditSelector: aSelector inCategory: category forBehavior: aBehavior loadedClass: aLoadedClass environmentId: envId [
	"every method in a packaged class is expected to be packaged (i.e. have a loaded method); the
		selector is one of a category of method environment envId"

	| compiledMethod |
	"the method of the selector, not a transient alias (Unicode comparison mode)"
	(compiledMethod := aBehavior rwCompiledMethodAt: aSelector environmentId: envId otherwise: nil)
		ifNil: [ 
			"interesting anomaly, but not necessarily a Rowan corruption issue ... category dictionary is not correct"
			GsFile
				gciLogServer:
					'**NOTE** no method or loaded method found for selector '
						, aSelector printString , 'in category ' , category , ' for class '
						, aBehavior printString.
			^ self ].
	Rowan image
		loadedMethodForMethod: compiledMethod
		ifAbsent: [ 
			| notification |
			compiledMethod isFromTrait
				ifTrue: [ 
					| trait |
					trait := compiledMethod origin.
					Rowan image
						loadedTraitForTrait: trait
						ifAbsent: [ 
							notification := (RwAuditMethodErrorNotification
								method: aSelector
								isMeta: aBehavior isMeta
								inClassNamed: aBehavior theNonMetaClass name
								isClassExtension: aLoadedClass isLoadedClassExtension
								intoPackageNamed: aLoadedClass loadedPackage name)
								description: 'Missing loaded trait';
								reason: #'missingLoadedTrait';
								yourself.
							notification signal
								ifTrue: [ 
									"record audit detail"
									self theAuditDetails
										add:
											((RwAuditMethodDetail
												for: aLoadedClass
												message:
													'Missing loaded trait: ' , trait name printString , ' for method' , aSelector
														, ' in class ' , aBehavior printString)
												reason: #'missingLoadedTrait';
												loadedMethod: nil;
												method: compiledMethod;
												selector: aSelector;
												behavior: aBehavior;
												yourself) ] ] ]
				ifFalse: [ 
					notification := (RwAuditMethodErrorNotification
						method: aSelector
						isMeta: aBehavior isMeta
						inClassNamed: aBehavior theNonMetaClass name
						isClassExtension: aLoadedClass isLoadedClassExtension
						intoPackageNamed: aLoadedClass loadedPackage name)
						description: 'Missing loaded method';
						reason: #'missingLoadedMethod';
						yourself.
					notification signal
						ifTrue: [ 
							"record audit detail"
							self theAuditDetails
								add:
									((RwAuditMethodDetail
										for: aLoadedClass
										message:
											'Missing loaded method: ' , aBehavior printString , '>>' , aSelector)
										reason: #'missingLoadedMethod';
										loadedMethod: nil;
										method: compiledMethod;
										selector: aSelector;
										behavior: aBehavior;
										yourself) ] ].
			^ self ]
]

{ #category : 'accessing' }
RwClsCommonAuditTool >> theAuditDetails [
	^ theAuditDetails ifNil: [ theAuditDetails := Array new ]
]

"
This class is intended to be loaded into a Rowan v2.2 image to repair and 
reload Rowan v2.2 after upgradeImage has been performed. 

The upgradeImage script removes all of the methods from kernel classes 
including the packaged Rowan extension methods. So after upgradeImage
has been run, it is necessary to reinstall the kernel class extension methods
for Rowan from a .gs file, so that Rowan is functional again.

After Rowan is functional, it is necessary to repair the damaged Rowan 
meta data for the Rowan project and any packaged extensions for 
customer application projects.

After repairing the damaged Rowan meta data, the latest version of 
Rowan v2.2 (masterV2.2 branch) is loaded into the image, at which point
the customer can reload their application projects to restore any kernel 
extension methods that may have been removed and update any other 
changes that they may have made to their application code.
"
Class {
	#name : 'UpgradeRowanV3',
	#superclass : 'Object',
	#instVars : [
		'upgradeFrom',
		'audit',
		'missingLoadedNotIdenticalCandidateMap',
		'repairedCount',
		'skipCount',
		'repairedByReload',
		'errorMessages',
		'auditErrors',
		'projectsHome',
		'skip',
		'shouldCommit'
	],
	#category : 'RowanUpgrade-Core'
}

{ #category : 'Rowan Upgrade' }
UpgradeRowanV3 class >> globalNamed: aString [
	"return nil if global not defined"

	^ GsSession currentSession objectNamed: aString asSymbol
]

{ #category : 'Rowan Upgrade' }
UpgradeRowanV3 class >> logMessage: message [
	GsFile gciLogServer: message
]

{ #category : 'private' }
UpgradeRowanV3 >> _analyzeAuditForMissingLoadedNotIdentical [
	"
		When we find the pattern of a pair of auditDetails for the same package, behavior 
		and selector, where one reason is #'missingLoadedMethodDetail' and the other 
		reason is #'methodsNotIdenticalDetail', they need to be repaired at the same 
		time using the method #repairMissingLoadedNotIdentical:forPackageName:andClassName:

		The candidates are kept by package: a behavior and a selector name a method only within one
		method environment, and a package's methods are all in one environment, so the methods of
		one selector in two packages may be different methods.
	"

	missingLoadedNotIdenticalCandidateMap := Dictionary new.
	audit
		keysAndValuesDo: [ :packageName :auditReport | 
			| packageCandidateMap |
			packageCandidateMap := missingLoadedNotIdenticalCandidateMap
				at: packageName
				ifAbsentPut: [ IdentityKeyValueDictionary new ].
			auditReport
				keysAndValuesDo: [ :theClassName :auditDetails | 
					| methodsNotIdenticalMap |
					methodsNotIdenticalMap := IdentityKeyValueDictionary new.
					(auditDetails
						select: [ :auditDetail | auditDetail reason == #'methodsNotIdentical' ])
						do: [ :auditDetail | 
							(methodsNotIdenticalMap
								at: auditDetail behavior
								ifAbsentPut: [ SymbolKeyValueDictionary new ])
								at: auditDetail selector
								put: auditDetail ].
					(auditDetails
						select: [ :auditDetail | auditDetail reason == #'missingLoadedMethod' ])
						do: [ :auditDetail | 
							((methodsNotIdenticalMap includesKey: auditDetail behavior)
								and: [ 
									(methodsNotIdenticalMap at: auditDetail behavior)
										includesKey: auditDetail selector ])
								ifTrue: [ 
									((packageCandidateMap
										at: auditDetail behavior
										ifAbsentPut: [ SymbolKeyValueDictionary new ])
										at: auditDetail selector
										ifAbsentPut: [ Dictionary new ])
										at: #'missingLoadedMethodDetail' put: auditDetail;
										at: #'methodsNotIdenticalDetail'
											put:
												((methodsNotIdenticalMap at: auditDetail behavior) at: auditDetail selector) ] ] ] ]
]

{ #category : 'migrate rowan' }
UpgradeRowanV3 >> _migrateRowanMigrateFromMethodSource [
	^ 'migrateFrom: oldLoadedPackage instVarMap: aMap
	| ivIndex |
	ivIndex := self class allInstVarNames indexOfIdentical: #''loadedTraits''.
	super migrateFrom: oldLoadedPackage instVarMap: aMap.
	(self instVarAt: ivIndex)
		ifNil: [ 
			self 
				instVarAt: ivIndex
				put: StringKeyValueDictionary new.
				^ self ]'
]

{ #category : 'migrate rowan' }
UpgradeRowanV3 >> _migrateRowanMigrateFromMethodSourceSelector [
	^ 'migrateFrom:instVarMap:'
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> adoptGemstoneBase [
	"classes that are new relative to the original GemStone version, need to be adopted prior to release"

	self gemstoneVersion >= '3.6.4' asRwGemStoneVersionNumber
		ifTrue: [ 
			| gciLibraryClass |
			"GciLibrary is a class that does not have managed source, as it is 
				generated and loaded on the fly. 
			The UnPackagedProject is a temporary project for classes that 
				do not have managed source."
			gciLibraryClass := Rowan globalNamed: 'GciLibrary'.
			Rowan packageTools disown disownClass: gciLibraryClass.
			Rowan packageTools adopt
				adoptClass: gciLibraryClass
				intoPackageNamed: 'UnPackaged-Globals' ].
	(self gemstoneVersion >= '3.6.4' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.6.4' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"CCalloutStructs is a new class in 3.6.4 that needs to be adopted 
				before reloading GemStone packages."
			Rowan packageTools adopt
				adoptClassNamed: 'CCalloutStructs'
				instanceSelectors: #()
				classSelectors: #()
				intoPackageNamed: 'Filein4Rowan' ].
	(self gemstoneVersion >= '3.6.3' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.6.3' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"AwsCredentials, AwsDataKey,  AwsError are new classes in 3.6.3 that need 
				to be adopted (along with all of their methods) before reloading 
				GemStone packages."
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'AwsCredentials')
				intoPackageNamed: 'Filein3B'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'AwsDataKey')
				intoPackageNamed: 'Filein3B'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'AwsError')
				intoPackageNamed: 'Filein3B' ].
	(self gemstoneVersion >= '3.7.0' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.0' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"GcFinalizeNotification, GsSftpRemoteFile, GsSftpSocket, GsSshSocket, 
				ReadByteStream, SshSocketError are new classes in 3.7.0 that need 
				to be adopted (along with all of their methods) before reloading 
				GemStone packages."
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'GcFinalizeNotification')
				intoPackageNamed: 'Filein4Rowan'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'GsSftpRemoteFile')
				intoPackageNamed: 'Filein3B'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'GsSftpSocket')
				intoPackageNamed: 'Filein3B'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'GsSshSocket')
				intoPackageNamed: 'Filein3B'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'ReadByteStream')
				intoPackageNamed: 'UnPackaged-Globals'.
			Rowan packageTools adopt
				adoptClass: (Rowan globalNamed: 'SshSocketError')
				intoPackageNamed: 'Filein3B' ].
	(self gemstoneVersion >= '3.7.2' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.2' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"RcKeyValueNoRebuildDictionary,  GsSshPrivateKey, GsSshPublicKey, AbstratTrait, Trait ClassTrait, GsTraitImpl are new classes in 3.7.2 that need 
				to be adopted (along with all of their methods) before reloading 
				GemStone packages."
			#('RcKeyValueNoRebuildDictionary' 'GsSshPrivateKey' 'GsSshPublicKey')
				do: [ :className | 
					Rowan packageTools adopt
						adoptClass: (Rowan globalNamed: className)
						intoPackageNamed: 'Filein3B' ].
			#('AbstractTrait' 'Trait' 'ClassTrait' 'GsTraitImpl')
				do: [ :className | 
					"target package is Filein2Traits, but it doesn't exist at this point in time"
					Rowan packageTools adopt
						adoptClass: (Rowan globalNamed: className)
						intoPackageNamed: 'Filein2Streams' ] ].
	(self gemstoneVersion >= '3.7.2' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber <= '3.7.2' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"REMOVE ME ... JUST A TEST in 3.7.2 -- HOWEVER, this is where adopts will need to be done if Traits are used in 3.7.2"
			(Rowan globalNamed: 'GenerateGsTestTrait')
				ifNotNil: [ 
					"REMOVE ME ... JUST A TEST in 3.7.2"
					Rowan packageTools adopt
						adoptTrait: (Rowan globalNamed: 'GenerateGsTestTrait')
						intoPackageNamed: 'Filein2Streams' ].

			(Rowan globalNamed: 'GenerateGsTestClass')
				ifNotNil: [ 
					"REMOVE ME ... JUST A TEST in 3.7.2"
					Rowan packageTools adopt
						adoptClass: (Rowan globalNamed: 'GenerateGsTestClass')
						intoPackageNamed: 'Filein2Streams' ] ].
	(self gemstoneVersion >= '3.7.5' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.5' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"ParallelDoExternalSession, ParallelDoHost, ParallelDoManager, ParallelDoReportStream, ParallelDoWorker, LogRotateNotification 
			and GsLog are new classes in 3.7.5 that need to be adopted  before reloading GemStone packages."
			{
				'ParallelDoExternalSession' .
				'ParallelDoHost' .
				'ParallelDoManager' . 
				'ParallelDoReportStream' .
				'ParallelDoWorker' . 
				'LogRotateNotification'
			 } do: [:newFilein3ClassName |
				Rowan packageTools adopt
					adoptClass:  (Rowan globalNamed: newFilein3ClassName)
					intoPackageNamed: 'Filein3A' ].
			Rowan packageTools adopt
				adoptClass:  (Rowan globalNamed: 'GsLog')
				intoPackageNamed: 'Filein3B'. ].
]

{ #category : 'upgrade rowan' }
UpgradeRowanV3 >> adoptRowan [
	"classes that are new relative to original Rowan version"

	(self gemstoneVersion >= '3.7.2' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.2' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"GsFileIn changed shape (again) in 3.7.2"
			{'currentPackage:'.
			'currentProject:'.
			'currentPackage'.
			'currentProject'}
				do: [ :selector | 
					((Rowan globalNamed: 'GsFileIn') rwCompiledMethodAt: selector environmentId: 0) rowanPackageName
						= Rowan unpackagedName
						ifTrue: [ 
							Rowan packageTools adopt
								adoptMethod: selector
								inClassNamed: 'GsFileIn'
								isMeta: false
								intoPackageNamed: 'Rowan-GemStone-Kernel-36x' ] ].	"
			New extension methods in packages different from class package for 3.7.2"
			{'_compareProperty:propertyVaue:againstBaseValue:'.
			'gs_symbolDictionary'.
			'gs_symbolDictionary:'}
				do: [ :selector | 
					((Rowan globalNamed: 'RwTraitDefinition') rwCompiledMethodAt: selector environmentId: 0)
						rowanPackageName = Rowan unpackagedName
						ifTrue: [ 
							Rowan packageTools adopt
								adoptMethod: selector
								inClassNamed: 'RwTraitDefinition'
								isMeta: false
								intoPackageNamed: 'Rowan-GemStone-Loader-Extensions-OnlyV2' ] ].
			{'addMovedClassToPatchSet:'}
				do: [ :selector | 
					((Rowan globalNamed: 'RwTraitMove') rwCompiledMethodAt: selector environmentId: 0) rowanPackageName
						= Rowan unpackagedName
						ifTrue: [ 
							Rowan packageTools adopt
								adoptMethod: selector
								inClassNamed: 'RwTraitMove'
								isMeta: false
								intoPackageNamed: 'Rowan-GemStone-Loader-Extensions-OnlyV2' ] ].
			{'addMovedMethodToPatchSet:'}
				do: [ :selector | 
					((Rowan globalNamed: 'RwTraitMethodMove') rwCompiledMethodAt: selector environmentId: 0)
						rowanPackageName = Rowan unpackagedName
						ifTrue: [ 
							Rowan packageTools adopt
								adoptMethod: selector
								inClassNamed: 'RwTraitMethodMove'
								isMeta: false
								intoPackageNamed: 'Rowan-GemStone-Loader-Extensions-OnlyV2' ] ].
			{'disownFromLoaded:'}
				do: [ :selector | 
					((Rowan globalNamed: 'RwGsLoadedSymbolDictTrait') rwCompiledMethodAt: selector environmentId: 0)
						rowanPackageName = Rowan unpackagedName
						ifTrue: [ 
							Rowan packageTools adopt
								adoptMethod: selector
								inClassNamed: 'RwGsLoadedSymbolDictTrait'
								isMeta: false
								intoPackageNamed: 'Rowan-GemStone-Kernel-36x' ] ] ]
]

{ #category : 'upgrade' }
UpgradeRowanV3 >> auditForProjectsNamed: theProjectNames [
	audit := KeyValueDictionary new.
	theProjectNames
		do: [ :prjName | 
			audit
				addAll:
					((self globalNamed: 'Rowan') projectTools audit auditForProjectNamed: prjName) ].
	self _analyzeAuditForMissingLoadedNotIdentical
]

{ #category : 'private' }
UpgradeRowanV3 >> commit [
	self shouldCommit
		ifTrue: [ System commit ]
]

{ #category : 'upgrade' }
UpgradeRowanV3 >> countAuditErrors [
	auditErrors ifNil: [ auditErrors := 0 ].
	errorMessages := nil.
	audit
		keysAndValuesDo: [ :packageName :classAuditErrors | 
			classAuditErrors
				keysAndValuesDo: [ :className :auditAssocs | 
					auditErrors := auditErrors + auditAssocs size.
					auditAssocs do: [ :assoc | self errorMessages add: assoc value message ] ] ].
	self logMessage: auditErrors printString , ' audit errors'
]

{ #category : 'upgrade customer' }
UpgradeRowanV3 >> customerProjectNames [
	^ (self globalNamed: 'Rowan') projectNames
		removeAllPresent: self rowanProjectNames , self gemstoneBaseProjectNames;
		yourself
]

{ #category : 'repair' }
UpgradeRowanV3 >> customerRepairDifferentMethodCategory: auditDetail [
	"different method categories are repaired by moving the method to the expected category"

	self
		repairDifferentMethodCategory: auditDetail
]

{ #category : 'upgrade customer' }
UpgradeRowanV3 >> customerRepairMap [
	"List of audit errors that would be expected in customer code if methods were 
		removed from classes managed by Rowan without updating the Rowan 
		metadata, as happens during upgradeImage"

	| repairMap |
	repairMap := Dictionary new.
	repairMap
		at: #'differentMethodCategory' put: #'customerRepairDifferentMethodCategory:';
		at: #'missingExtensionCategory' put: #'repairedWhenDefinitionsReloaded:';
		at: #'missingCompiledMethod' put: #'customerRepairMissingCompiledMethod:';
		at: #'missingCompiledMethodsForLoadedClassExtension'
			put: #'customerRepairMissingCompiledMethod:';
		at: #'missingLoadedMethod' put: #'customerRepairMissingLoadedMethod:';
		at: #'methodsNotIdentical' put: #'customerRepairNonIdenticalMethod:';
		at: #'differentComment' put: #'repairedWhenDefinitionsReloaded:';
		at: #'differentCategory' put: #'repairedWhenDefinitionsReloaded:';
		yourself.
	^ repairMap
]

{ #category : 'repair' }
UpgradeRowanV3 >> customerRepairMissingCompiledMethod: auditDetail [
	"missing compiled methods (because upgradeImage has removed them) can be repaired by 
		removing the associated loaded method, which will allow the method to be loaded 
		into the image, when project is reloaded"

	self
		repairMissingCompiledMethod:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'repair' }
UpgradeRowanV3 >> customerRepairMissingLoadedMethod: auditDetail [
	"missing loaded methods are a special case of missing compiled method, 
		where the compiled method was initially removed and then replaced 
		by a new compiled method thus losing the reference the loaded method, 
		can be repaired by splicing the loaded method into the new compiled method"

	self repairMissingLoadedMethod: auditDetail
]

{ #category : 'repair' }
UpgradeRowanV3 >> customerRepairNonIdenticalMethod: auditDetail [
	"nonIdentical methods (because upgradeImage has removed and recompiled the 
		compiled method, leaving the loaded method referencing a dangling compiled 
		method reference) can be repaired by slicing the new compiled method into 
		the loaded method. The method to be loaded into the image, if the source of
		the new method doesn't match the source of the incoming method."

	self
		repairNonIdenticalMethodFor:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'private' }
UpgradeRowanV3 >> cypressClassNames [
	"Rowan v1.2.13 Cypress class names"

	^ {'CypressLoaderErrorNotification'.
	'CypressFileSystemGitRepository'.
	'CypressUnknownPackageInformation'.
	'CypressAbstractPackageFiler'.
	'CypressFileUtilities'.
	'CypressFlexiblePackageReader'.
	'CypressHierarchicalUrl'.
	'CypressSnapshot'.
	'CypressHttpsUrl'.
	'CypressDictionaryRepository'.
	'CypressPackageStringComparator'.
	'CypressLoaderError'.
	'CypressObject'.
	'CypressConflictingPackageInformation'.
	'CypressFileTreeFormatPackageReader'.
	'CypressPatch'.
	'CypressTopazUrl'.
	'CypressSmalltalkUrl'.
	'CypressEnvironmentPackageManager'.
	'CypressBrowserUrl'.
	'CypressMailtoUrl'.
	'CypressJsonParser'.
	'CypressStructure'.
	'CypressPackageWriter'.
	'CypressAddition'.
	'CypressVersionReference'.
	'CypressGsGeneralDependencySorter'.
	'CypressUrl'.
	'CypressTopazFileoutWriter'.
	'CypressError'.
	'CypressFileTreeFormatPackageWriter'.
	'CypressFileUrl'.
	'CypressPackageComparator'.
	'CypressStrictFileTreeFormatDoNothingPackageWriter'.
	'CypressGitFileUrl'.
	'CypressAbstractFileoutWriter'.
	'CypressPackageManager'.
	'CypressAbstractFileoutRepository'.
	'CypressAbstractRepository'.
	'CypressGemStoneDirectoryUtilities'.
	'CypressDefinition'.
	'CypressKnownPackageInformation'.
	'CypressDefinitionIndex'.
	'CypressResolvedReference'.
	'CypressSmalltalkFileoutWriter'.
	'CypressFileSystemRepository'.
	'CypressCypressFileUrl'.
	'CypressClassStructure'.
	'CypressJsonError'.
	'CypressFileTreeFormatFileUrl'.
	'CypressEnvironmentDependencySorter'.
	'CypressReference'.
	'CypressFileTreeReadOnlyFileUrl'.
	'CypressModification'.
	'CypressMessageDigestStream'.
	'CypressSmalltalkRepository'.
	'CypressEnvironmentLoader'.
	'CypressHttpUrl'.
	'CypressPackageManager3'.
	'CypressPackageReader'.
	'CypressFtpUrl'.
	'CypressPackageManager2'.
	'CypressLoaderMissingClasses'.
	'CypressRemoval'.
	'CypressPackageStructure'.
	'CypressLaxFileUrl'.
	'CypressMethodStructure'.
	'CypressGenericUrl'.
	'CypressPackageDefinition'.
	'CypressPackageReference'.
	'CypressMethodDefinition'.
	'CypressDoNothingPackageReader'.
	'CypressClassDefinition'.
	'CypressPatchOperation'.
	'CypressAbstractFileUrl'.
	'CypressAbstractPackageWriter'.
	'CypressGitFileTreeUrl'.
	'CypressPackageInformation'.
	'CypressLoader'.
	'CypressAbstractPackageInformation'.
	'CypressAbstractPackageReader'.
	'CypressEnvironmentPackageDefinition'.
	'CypressEclipsedPackageInformation'.
	'CypressTopazRepository'.
	'CypressDependencySorter'}
]

{ #category : 'accessing' }
UpgradeRowanV3 >> errorMessages [
^ errorMessages ifNil: [ errorMessages := Bag new ].

]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseClassRepairCategoryWhenDefinitionsReloaded: classAuditDetail [
	"loaded classes in the (UnPackagedProject cannot be repaired by reload, since they are not reloaded"

	| loadedClass |
	self
		logMessage:
			'In #gemstoneBaseClassRepairCategoryWhenDefinitionsReloaded: for '
				, classAuditDetail printString.
	loadedClass := classAuditDetail loadedClass.

	loadedClass loadedPackage name = 'UnPackaged-Globals'
		ifFalse: [ 
			"Only UnPackaged-Globals need repair, the rest will be reparied when definition is reloaded"
			self
				logMessage:
					'skipping repair for  ' , loadedClass name printString , ' ... in package: '
						, loadedClass loadedPackage name.
			repairedByReload := self repairedByReload + 1.
			^ self ].	"
	Update the loaded class to match the class"
	self
		logMessage:
			'updating  category repair for  ' , loadedClass name printString , ' ... in package: '
				, loadedClass loadedPackage name.
	repairedByReload := self repairedByReload + 1.
	loadedClass propertyAt: #category put: loadedClass handle category
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseClassRepairCommentWhenDefinitionsReloaded: classAuditDetail [
	"loaded classes in the (UnPackagedProject cannot be repaired by reload, since they are not reloaded"

	| loadedClass |
	self
		logMessage:
			'In #gemstoneBaseClassRepairCommentWhenDefinitionsReloaded: for '
				, classAuditDetail printString.
	loadedClass := classAuditDetail loadedClass.
	loadedClass loadedPackage name = 'UnPackaged-Globals'
		ifFalse: [ 
			"Only UnPackaged-Globals need repair, the rest will be reparied when definition is reloaded"
			self
				logMessage:
					'skipping repair for  ' , loadedClass name printString , ' ... in package: '
						, loadedClass loadedPackage name.
			repairedByReload := self repairedByReload + 1.
			^ self ].	"
	self
		logMessage:
			'updating  comment repair for  ' , loadedClass name printString , ' ... in package: '
				, loadedClass loadedPackage name.
	Update the loaded class to match the class"
	repairedByReload := self repairedByReload + 1.
	loadedClass propertyAt: #comment put:  loadedClass handle comment
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> gemstoneBaseProjectNames [
	"The list of projects that are in the standard base image ... excluding Rowan"

	^ #('Announcements' 'FileSystemGs' 'gemstoneBaseImage' 'RemoteServiceReplication' 'RowanClientServices' 'UnPackaged' )
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseRepairClassesNotIdentical: auditDetail [
	"classes not identical when the loadedClass is referencing an older version of class whose shape 
		changed during upgradeImage of GemStone, can be repaired by adopting the class into a 
		package ... and when the definition for the new version of the class is loaded the class will be 
		moved to the correct package"

	self
		repairClassesNotIdentical: auditDetail loadedClass name
		inPackageNamed: auditDetail loadedClass loadedPackage name
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseRepairDifferentMethodCategory: auditDetail [
	"different method categories are repaired by moving the method to the expected category"

	self
		repairDifferentMethodCategory: auditDetail
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> gemstoneBaseRepairMap [
	"List of audit errors that would be expected in gemsteBaseImage code if methods were 
		removed from classes managed by Rowan without updating the Rowan 
		metadata, as happens during upgradeImage"

	| repairMap |
	repairMap := Dictionary new.
	repairMap
		at: #'classesNotIdentical' put: #'gemstoneBaseRepairClassesNotIdentical:';
		at: #'differentMethodCategory'
			put: #'gemstoneBaseRepairDifferentMethodCategory:';
		at: #'missingExtensionCategory' put: #'repairedWhenDefinitionsReloaded:';
		at: #'missingCompiledMethod' put: #'gemstoneBaseRepairMissingCompiledMethod:';
		at: #'missingCompiledMethodsForLoadedClassExtension'
			put: #'gemstoneBaseRepairMissingCompiledMethod:';
		at: #'missingLoadedMethod' put: #'gemstoneBaseRepairMissingLoadedMethod:';
		at: #'methodsNotIdentical' put: #'gemstoneBaseRepairNonIdenticalMethod:';
		at: #'differentClassInstVars' put: #'repairedWhenDefinitionsReloaded:';
		at: #'differentComment' put: #'gemstoneBaseClassRepairCommentWhenDefinitionsReloaded:';
		at: #'differentCategory' put: #'gemstoneBaseClassRepairCategoryWhenDefinitionsReloaded:';
		at: #'loadedPackageNotInRegistry' put: #'repairLoadedPackageNotInRegistry:';
		yourself.
	^ repairMap
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseRepairMissingCompiledMethod: auditDetail [
	"missing compiled methods (because upgradeImage has removed them) can be repaired by 
		removing the associated loaded method, which will allow the method to be loaded 
		into the image, when project is reloaded"

	self
		repairMissingCompiledMethod:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseRepairMissingLoadedMethod: auditDetail [
	"missing loaded methods are a special case of missing compiled method, 
		where the compiled method was initially removed and then replaced 
		by a new compiled method thus losing the reference the loaded method, 
		can be repaired by splicing the loaded method into the new compiled method"

	self repairMissingLoadedMethod: auditDetail
]

{ #category : 'repair' }
UpgradeRowanV3 >> gemstoneBaseRepairNonIdenticalMethod: auditDetail [
	"nonIdentical methods (because upgradeImage has removed and recompiled the 
		compiled method, leaving the loaded method referencing a dangling compiled 
		method reference) can be repaired by slicing the new compiled method into 
		the loaded method. The method to be loaded into the image, if the source of
		the new method doesn't match the source of the incoming method."

	self
		repairNonIdenticalMethodFor:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'accessing' }
UpgradeRowanV3 >> gemstoneVersion [
	^ self gsVersion asRwGemStoneVersionNumber
]

{ #category : 'private' }
UpgradeRowanV3 >> globalNamed: aString [
	"return nil if global not defined"

	^ self class globalNamed: aString
]

{ #category : 'accessing' }
UpgradeRowanV3 >> gsVersion [
	^ System gemVersionReport at: 'gsVersion'
]

{ #category : 'private' }
UpgradeRowanV3 >> logMessage: message [
	self class logMessage: message
]

{ #category : 'migrate rowan' }
UpgradeRowanV3 >> migrateRowan [
	"RwLoadedPackage has a new instance variable loadedTraits"

	| oldVersion instances |
	oldVersion := self rowanMigrateTo.
	instances := SystemRepository listInstances: {oldVersion}.
	(instances at: 1) do: [ :instance | instance migrate ].
	(instances at: 1) do: [ :instance | instance loadedTraits ].
	(instances at: 1) collect: [ :instance | instance loadedTraits ].
	RwGsLoadedSymbolDictPackage
		removeSelector: self _migrateRowanMigrateFromMethodSourceSelector
]

{ #category : 'upgrade' }
UpgradeRowanV3 >> moveCypressClassesToGlobals: cypressClassNames [
	"upgradeImage moves Cypress* classes in Globals to ObsoleteClasses
		(associated with upgrade from 3.4.x), so we need to restore the 
		Cypress classes currently used by v1.2.x"

	cypressClassNames
		do: [ :name | 
			(ObsoleteClasses associationAt: name asSymbol ifAbsent: [  ])
				ifNotNil: [ :assoc | Globals addAssociation: assoc ] ]
]

{ #category : 'accessing' }
UpgradeRowanV3 >> projectsHome [
	^ projectsHome ifNil: [ projectsHome := '$ROWAN_PROJECTS_HOME' ]
]

{ #category : 'accessing' }
UpgradeRowanV3 >> projectsHome: aPathString [
	projectsHome := aPathString
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> readBaseImageSHA [
	| lineCount |
	lineCount := 0.
	'$GEMSTONE/version.txt' asFileReference
		readStreamDo: [ :stream | 
			[ stream atEnd ]
				whileFalse: [ 
					| line |
					line := stream nextLine.
					lineCount := lineCount + 1.
					lineCount = 2
						ifTrue: [ ^ line substringsSpace at: 4 ] ] ]
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> readExternalProjectSHAS [
	| keyMap projectSHAMap |
	keyMap := Dictionary new.	"map between the externals sha project key and the base project name"
	keyMap
		at: 'RowanClientServicesV3' put: 'RowanClientServices';
		at: 'RowanV3' put: 'Rowan';
		yourself.
	projectSHAMap := Dictionary new.
	'$GEMSTONE/externals.sha.txt' asFileReference
		readStreamDo: [ :stream | 
			[ stream atEnd ]
				whileFalse: [ 
					| line projectKey projectSHAKey |
					line := stream nextLine substringsSpace.
					projectKey := line at: 1.
					projectSHAKey := keyMap at: projectKey ifAbsent: [ projectKey ].
					projectSHAMap at: projectSHAKey put: (line at: 2) ] ].
	^ projectSHAMap
]

{ #category : 'upgrade customer' }
UpgradeRowanV3 >> reloadCustomer [
	| customerProjectNames |
	customerProjectNames := self customerProjectNames reject: [:projectName | projectName = 'UnPackaged' ].
	customerProjectNames
		do: [ :projectName | 
			self logMessage: 'Loading ' , projectName.
			(self globalNamed: 'Rowan') projectTools load loadProjectNamed: projectName ]
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> reloadGemstoneBase [
	| project platformConditionalAttributes projectName loadSpecSet projectDefinitionSet  |
	projectName := 'gemstoneBaseImage'.
	self upgradeUnPackagedProject.
	self adoptGemstoneBase.
	self logMessage: 'gemstoneBaseImage Loading ' , projectName.
	project := Rowan projectNamed: projectName.
	platformConditionalAttributes := project platformConditionalAttributes
		collect: [ :attribute | 
			"replace old GemStone version with current GemStone version"
			(attribute isKindOf: RwGemStoneVersionNumber)
				ifTrue: [ (System gemVersionReport at: 'gsVersion') asRwGemStoneVersionNumber ]
				ifFalse: [ attribute ] ].
	loadSpecSet := project loadedLoadSpecifications.
	projectDefinitionSet := loadSpecSet read: platformConditionalAttributes.
	[ projectDefinitionSet load ]
		on: CompileWarning , RwExecuteClassInitializeMethodsAfterLoadNotification
		do: [ :ex | 
			(ex isKindOf: CompileWarning)
				ifTrue: [ ex resume ]
				ifFalse: [ 
					(ex isKindOf: RwExecuteClassInitializeMethodsAfterLoadNotification)
						ifTrue: [ 
							"skip auto initialization for certain classes"
							({GsCurrentSession.
							GsPackagePolicy.
							Upgrade1B.
							Upgrade2A.
							Upgrade2C.
							Upgrade3Init} includes: ex candidateClass)
								ifTrue: [ 
									"skip initialization"
									ex resume: false ]
								ifFalse: [ ex resume: true ] ] ] ]
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> reloadGemStoneProjects [
	"reload the base gemstone projects, excluding gemstoneBaseImage and UnPackaged project"

	| loadSpecSet |
	loadSpecSet := RwLoadSpecSet new.
	projectsHome := '$GEMSTONE/projects'.
	((self gemstoneBaseProjectNames copyWithout: 'gemstoneBaseImage') copyWithout: 'UnPackaged')
		do: [ :projectName | 
			| loadSpec project platformConditionalAttributes |
			self logMessage: 'gemstoneBaseImage Loading ' , projectName.
			project := Rowan projectNamed: projectName.
			loadSpec := project loadSpecification.
			loadSpecSet addLoadSpec: loadSpec.
			loadSpec
				projectsHome: projectsHome;
				readOnlyDiskUrl:
						'file:'
								,
									(projectsHome , '/' , loadSpec projectAlias) asFileReference pathString;
				yourself.
			platformConditionalAttributes := project platformConditionalAttributes
				collect: [ :attribute | 
					"replace old GemStone version with current GemStone version"
					(attribute isKindOf: RwGemStoneVersionNumber)
						ifTrue: [ (System gemVersionReport at: 'gsVersion') asRwGemStoneVersionNumber ]
						ifFalse: [ attribute ] ].
			loadSpec customConditionalAttributes: platformConditionalAttributes ].
	[ loadSpecSet load ]
		on: CompileWarning
		do: [ :ex | ex resume ]
]

{ #category : 'upgrade rowan' }
UpgradeRowanV3 >> reloadRowan [
	| project platformConditionalAttributes loadSpecSet projectDefinitionSet |
	self adoptRowan.
	project := Rowan projectNamed: 'Rowan'.
	platformConditionalAttributes := project platformConditionalAttributes
		collect: [ :attribute | 
			"replace old GemStone version with current GemStone version"
			(attribute isKindOf: RwGemStoneVersionNumber)
				ifTrue: [ (System gemVersionReport at: 'gsVersion') asRwGemStoneVersionNumber ]
				ifFalse: [ attribute ] ].
	loadSpecSet := project loadedLoadSpecifications.
	projectDefinitionSet := loadSpecSet read: platformConditionalAttributes.
	[ projectDefinitionSet load ]
		on: CompileWarning
		do: [ :ex | ex resume ]
]

{ #category : 'upgrade' }
UpgradeRowanV3 >> repairAuditFailures: repairMap [
	errorMessages := nil.
	audit
		keysAndValuesDo: [ :packageName :auditReport | 
			| reason |
			auditReport
				keysAndValuesDo: [ :className :auditDetails | 
					| repairedDetails |
					repairedDetails := IdentitySet new.
					auditDetails
						do: [ :auditDetail | 
							(repairedDetails includes: auditDetail)
								ifFalse: [ 
									"package audit details do not have associated behavior, so skip this clause"
									auditDetail isPackageDetail
										ifFalse: [ 
											| behavior |
											behavior := auditDetail behavior.
											auditDetail selector
												ifNotNil: [ :theSelector | 
													((missingLoadedNotIdenticalCandidateMap
														at: packageName
														ifAbsent: [ IdentityKeyValueDictionary new ])
														at: behavior
														ifAbsent: [  ])
														ifNotNil: [ :selectorDetailMap | 
															(selectorDetailMap at: theSelector ifAbsent: [  ])
																ifNotNil: [ :detailDict | 
																	self
																		repairMissingLoadedNotIdenticalFor: theSelector
																		detailDict: detailDict
																		repairedDetails: repairedDetails
																		forPackageName: packageName
																		andBehavior: behavior ] ] ] ].
									(repairedDetails includes: auditDetail)
										ifFalse: [ 
											| message repairSelector |
											reason := auditDetail reason.
											message := auditDetail message.
											self errorMessages add: message.
											repairSelector := repairMap
												at: reason
												ifAbsent: [ 
													self skip
														ifTrue: [ #'skipRepair:' ]
														ifFalse: [ self error: 'unrepairable audit error: ' , message printString ] ].
											self perform: repairSelector with: auditDetail ] ] ] ] ].
	self repairSummary
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairClassesNotIdentical: className inPackageNamed: packageName [
	| loadedClass loadedPackage theClass |
	loadedPackage := (self globalNamed: 'Rowan') image
		loadedPackageNamed: packageName.
	loadedClass := loadedPackage
		classOrExtensionForClassNamed: className
		ifAbsent: [ 
			self
				error:
					'  Could not repair classes not identical: ' , className , ' for package '
						, packageName , ' (No loaded class or loaded extension class found for '
						, className printString , ' in package ' , packageName , ')' ].
	theClass := Rowan globalNamed: className.
	loadedClass handle ~~ theClass
		ifFalse: [ 
			"confirm the audit issue -- classes not identical"
			self
				error:
					'Invalid method audit details for repair of classesNotIdentical. The class named '
						, className printString
						, ' does match the handle for the loaded class in package '
						, packageName printString ].
	loadedClass isLoadedClassExtension
		ifFalse: [ 
			"the class is adopted below, which refuses a session method; refuse it before the
				orphaned loaded class is removed, so that a refusal changes nothing"
			Rowan packageTools adopt
				refuseSessionMethodsOfClass: theClass
				intoPackageNamed: packageName ].
	(loadedPackage loadedClasses includesKey: className)
		ifTrue: [ loadedPackage loadedClasses removeKey: className ]
		ifFalse: [ loadedPackage loadedClassExtensions removeKey: className ].	"remove the orphaned loaded class"
	loadedClass isLoadedClassExtension
		ifTrue: [  ]
		ifFalse: [ 
			"adopt the class into packageName ...when gemstonBaseImage loaded, the loaded class is expected to be moved to the correct package"
			Rowan packageTools adopt adoptClass: theClass intoPackageNamed: packageName ].
	self
		logMessage:
			'  Repair classes not identical: ' , loadedClass name , ' for package '
				, packageName.
	repairedCount := self repairedCount + 1.
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairDifferentMethodCategory: auditDetail [
	"different method categories are repaired by moving the method to the expected category, in
		the loaded method's environment"

	self
		repairDifferentMethodCategory:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		expectedCategory: auditDetail category
		inBehavior: auditDetail behavior
		inPackageNamed: auditDetail loadedMethod loadedPackage name
		environmentId:
			(auditDetail loadedMethod handle
				ifNil: [ 0 ]
				ifNotNil: [ :loadedHandle | loadedHandle environmentId ])
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairDifferentMethodCategory: methodSpec expectedCategory: category inBehavior: aBehavior inPackageNamed: packageName [
	"missing compiled methods (because upgradeImage has removed them) can be repaired by 
		removing the associated loaded method, which will allow the method to be loaded 
		into the image, when project is reloaded"

	self
		repairDifferentMethodCategory: methodSpec
		expectedCategory: category
		inBehavior: aBehavior
		inPackageNamed: packageName
		environmentId: 0
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairDifferentMethodCategory: methodSpec expectedCategory: category inBehavior: aBehavior inPackageNamed: packageName environmentId: envId [
	"move the method of method environment envId to the expected category"

	| selector |
	selector := self selectorFromMethodSpec: methodSpec.
	(aBehavior includesCategory: category environmentId: envId)
		ifFalse: [ aBehavior addCategory: category environmentId: envId ].
	aBehavior moveMethod: selector toCategory: category environmentId: envId.
	self
		logMessage:
			'  Repair different method category: ' , aBehavior printString , '>>' , selector
				, ' to ' , category , ' for package ' , packageName.
	repairedCount := self repairedCount + 1.
]

{ #category : 'accessing' }
UpgradeRowanV3 >> repairedByReload [
	^ repairedByReload ifNil: [ repairedByReload := 0 ].

]

{ #category : 'accessing' }
UpgradeRowanV3 >> repairedCount [
	^ repairedCount ifNil: [ repairedCount := 0 ].

]

{ #category : 'repair' }
UpgradeRowanV3 >> repairedWhenDefinitionsReloaded:ignoredMethod [ 
	repairedByReload := self repairedByReload + 1
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairLoadedPackageNotInRegistry: auditDetail [
	"loadedPackageNotInRegistry occur because a symbol dictionary where 
		the package is registered is no longer in the symbol list. To repair
		we put the symbol dictionary in the transient symbol list and disown
		the package."

	| loadedPackage symbolDictName sess transientSymbolList symbolDict |
	loadedPackage := auditDetail owner.
	symbolDictName := loadedPackage packageSymbolDictionaryName.
	(#('GsCompilerClasses' 'ObsoleteClasses') includes: symbolDictName)
		ifFalse: [ 
			self
				error:
					'The symbol dictionary ' , symbolDictName printString
						, ' for the loaded package ' , loadedPackage key printString
						,
							' is not in the list of repairable symbol dictionaries (GsCompilerClasses)' ].
	sess := GsCurrentSession currentSession.
	sess _transientSymbolList ifNil: [ System refreshTransientSymbolList ].
	transientSymbolList := sess transientSymbolList.
	symbolDict := Globals at: symbolDictName asSymbol.
	transientSymbolList insertObject: symbolDict at: 1.

	Rowan packageTools disown disownPackageNamed: loadedPackage key
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingCompiledMethod: auditDetail [
	"missing compiled methods (because upgradeImage has removed them) can be repaired by 
		removing the associated loaded method, which will allow the method to be loaded 
		into the image, when project is reloaded"

	self
		repairMissingCompiledMethod:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingCompiledMethod: methodSpec inClassNamed: className isMeta: isMeta inPackageNamed: packageName [
	"missing compiled methods (because upgradeImage has removed them) can be repaired by 
		removing the associated loaded method, which will allow the method to be loaded 
		into the image, when project is reloaded"

	| loadedClass loadedPackage selector loadedMethod |
	selector := self selectorFromMethodSpec: methodSpec.
	loadedPackage := (self globalNamed: 'Rowan') image
		loadedPackageNamed: packageName.
	loadedClass := loadedPackage
		classOrExtensionForClassNamed: className
		ifAbsent: [ 
			self
				error:
					'  Could not repair missing compiled method: ' , className
						,
							(isMeta
								ifTrue: [ ' class' ]
								ifFalse: [ '' ]) , '>>' , selector , ' for package ' , packageName
						, ' (No loaded class or loaded extension class found for '
						, className printString , ' in package ' , packageName , ')' ].
	loadedMethod := isMeta
		ifTrue: [ loadedClass loadedClassMethods at: selector ]
		ifFalse: [ loadedClass loadedInstanceMethods at: selector ].
	loadedClass removeLoadedMethod: loadedMethod.
	self
		logMessage:
			'  Repair missing compiled method: ' , loadedClass name
				,
					(isMeta
						ifTrue: [ ' class' ]
						ifFalse: [ '' ]) , '>>' , selector , ' for package ' , packageName.
	repairedCount := self repairedCount + 1.
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingLoadedMethod: auditDetail [
	"missing loaded methods are a special case of missing compiled method, 
		where the compiled method was initially removed and then replaced 
		by a new compiled method thus losing the reference the loaded method, 
		can be repaired by splicing the loaded method into the new compiled method, in the
		environment of that compiled method"

	self
		repairMissingLoadedMethod:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedClassOrClassExtension loadedPackage name
		environmentId:
			(auditDetail method
				ifNil: [ 0 ]
				ifNotNil: [ :aMethod | aMethod environmentId ])
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingLoadedMethod: methodSpec inClassNamed: className isMeta: isMeta inPackageNamed: packageName [
	"There are two use cases for missing loaded methods:
		1. the reference to the loaded method from the compiled method is missing,
			but the loaded method itself is present
		2. the reference to a loaded method from the compiled method is missing
			AND the loaded method itself is missing
		Missing loaded methods are a special case of missing compiled method, 
		where the compiled method was initially removed and then replaced 
		by a new compiled method thus losing the reference the loaded method, 
		can be repaired by splicing the loaded method into the new compiled method"

	self
		repairMissingLoadedMethod: methodSpec
		inClassNamed: className
		isMeta: isMeta
		inPackageNamed: packageName
		environmentId: 0
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingLoadedMethod: methodSpec inClassNamed: className isMeta: isMeta inPackageNamed: packageName environmentId: envId [
	"repair the missing loaded method of the compiled method of method environment envId. When that
		method is a session method that shadows the persistent method of the selector, the loaded
		method found is given to the persistent method, unless it is the session method's own"

	| loadedClass loadedPackage selector loadedMethod theCompiledMethod theBehavior thePackageName shadowingPackage persistentMethod |
	thePackageName := packageName.
	selector := self selectorFromMethodSpec: methodSpec.
	loadedPackage := (self globalNamed: 'Rowan') image
		loadedPackageNamed: packageName.
	loadedClass := loadedPackage
		classOrExtensionForClassNamed: className
		ifAbsent: [ 
			self
				error:
					'  Could not repair missing loaded method: ' , className
						,
							(isMeta
								ifTrue: [ ' class' ]
								ifFalse: [ '' ]) , '>>' , selector
						, ' (No loaded class or loaded extension class found for '
						, className printString , ')' ].
	theBehavior := loadedClass handle.
	isMeta
		ifTrue: [ theBehavior := theBehavior class ].
	"the method of the selector, not a transient alias (Unicode comparison mode)"
	(theCompiledMethod := theBehavior
		rwCompiledMethodAt: selector asSymbol
		environmentId: envId
		otherwise: nil)
		ifNil: [ 
			self
				error:
					'  Could not repair missing loaded method: ' , loadedClass name
						,
							(isMeta
								ifTrue: [ ' class' ]
								ifFalse: [ '' ]) , '>>' , selector , ' (No compiled method ' , className
						,
							(isMeta
								ifTrue: [ ' class>>' ]
								ifFalse: [ '>>' ]) , selector , ' found)' ].
	loadedMethod := isMeta
		ifTrue: [ loadedClass loadedClassMethods at: selector ifAbsent: [  ] ]
		ifFalse: [ loadedClass loadedInstanceMethods at: selector ifAbsent: [  ] ].
	loadedMethod
		ifNil: [ 
			"at the time of the audit failure, the actual package involved is not known for certain, 
				so if there is no loaded method for the selector in the loadedClass associated with
				given package, then we need to scan the loaded class extensions for this class to
				find the correct loaded method"
			(Rowan image loadedClassExtensionsForClass: theBehavior theNonMetaClass)
				do: [ :loadedClassExtension | 
					loadedMethod
						ifNil: [ 
							(isMeta
								ifTrue: [ loadedClassExtension loadedClassMethods at: selector ifAbsent: [  ] ]
								ifFalse: [ loadedClassExtension loadedInstanceMethods at: selector ifAbsent: [  ] ])
								ifNotNil: [ :candidate | 
									"only a loaded method of the compiled method's environment"
									(candidate handle
										ifNil: [ 0 ]
										ifNotNil: [ :candidateHandle | candidateHandle environmentId ]) = envId
										ifTrue: [ 
											loadedMethod := candidate.
											thePackageName := loadedClassExtension packageName ] ] ] ].
			loadedMethod
				ifNil: [ 
					"If we are still unable to find a loaded method, then we assume that this is a 
						newly added kernel method for this version of GemStone ... adopt the 
						method into the loadedPackage (any package will do) and expect correction 
						during post repair load. The method is adopted in its own environment, so into
						a package of that environment: the given package, or else a package of its
						project that extends the class in that environment."
					(loadedPackage loadedProject gemstoneMethodEnvForPackageNamed: packageName) = envId
						ifFalse: [ 
							((Rowan image loadedClassExtensionsForClass: theBehavior theNonMetaClass)
								detect: [ :loadedClassExtension | 
									loadedClassExtension loadedProject name = loadedPackage loadedProject name
										and: [ 
											(loadedClassExtension loadedProject
												gemstoneMethodEnvForPackageNamed: loadedClassExtension packageName) = envId ] ]
								ifNone: [  ])
								ifNotNil: [ :loadedClassExtension | thePackageName := loadedClassExtension packageName ] ].
					Rowan packageTools adopt
						adoptMethod: selector
						inClassNamed: className
						isMeta: isMeta
						environmentId: envId
						intoPackageNamed: thePackageName.
					self
						logMessage:
							'  Adopt missing loaded method: ' , loadedClass name
								,
									(isMeta
										ifTrue: [ ' class' ]
										ifFalse: [ '' ]) , '>>' , selector , ' in package named '
								, thePackageName.
					repairedCount := self repairedCount + 1.
					^ self ] ].
	shadowingPackage := theBehavior
		rwSessionMethodPackageAt: selector
		environmentId: envId.
	(shadowingPackage notNil and: [ loadedMethod handle ~~ theCompiledMethod ])
		ifTrue: [
			"a session method shadows the persistent method of the selector, and the loaded method is not
				the session method's: it is the persistent method's, when that method is not another
				loaded method's; otherwise refuse, before anything is changed"
			persistentMethod := (theBehavior persistentMethodDictForEnv: envId)
				ifNotNil: [ :methodDict | methodDict at: theCompiledMethod selector otherwise: nil ].
			(persistentMethod notNil
				and: [
					(Rowan image loadedMethodForMethod: persistentMethod ifAbsent: [  ])
						ifNil: [ true ]
						ifNotNil: [ :persistentLoadedMethod | persistentLoadedMethod == loadedMethod ] ])
				ifFalse: [
					self
						error:
							'  Could not repair missing loaded method: ' , loadedClass name
								,
									(isMeta
										ifTrue: [ ' class' ]
										ifFalse: [ '' ]) , '>>' , selector , ' (the method of method environment '
								, envId printString , ' is a session method of the GsPackage '
								, shadowingPackage name asString printString
								, ', which shadows no persistent method of the loaded method of package '
								, thePackageName , ')' ].
			theCompiledMethod := persistentMethod ].
	theCompiledMethod _origin: loadedMethod.
	loadedMethod handle: theCompiledMethod.
	self
		logMessage:
			'  Repair missing loaded method: ' , loadedClass name
				,
					(isMeta
						ifTrue: [ ' class' ]
						ifFalse: [ '' ]) , '>>' , selector , ' for package ' , thePackageName
				,
					(theCompiledMethod == persistentMethod
						ifTrue: [
							' (the persistent method, which a session method of the GsPackage '
								, shadowingPackage name asString printString , ' shadows)' ]
						ifFalse: [ '' ]).
	repairedCount := self repairedCount + 1.
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingLoadedNotIdentical: candidateDetailMap [
	| repairedDetails |
	repairedDetails := IdentitySet new.
	^ repairedDetails
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairMissingLoadedNotIdenticalFor: theSelector detailDict: detailDict repairedDetails: repairedDetails forPackageName: packageName andBehavior: aBehavior [
	"
		When we find the pattern of a pair of auditDetails for the same package, class 
		and class, where one reason is #'missingLoadedMethodDetail' and the other 
		reason is #'methodsNotIdenticalDetail', they need to be repaired at the same 
		time using this method
	"

	| methodsNotIdenticalDetail loadedClass theMethod loadedClasses theClass |
	methodsNotIdenticalDetail := detailDict at: #'methodsNotIdenticalDetail'.
	theClass := aBehavior theNonMetaClass.
	loadedClasses := Rowan image loadedClassExtensionsForClass: theClass.
	(Rowan image loadedClassForClass: theClass ifAbsent: [  ])
		ifNotNil: [ :lc | loadedClasses add: lc ].
	loadedClass := loadedClasses
		detect: [ :loadedClassOrExtension | loadedClassOrExtension loadedPackage name = packageName ].	"it IS possible that there will be no matching package, but we'll have to deal with that later"
	"the method of the selector in the loaded method's environment, not a transient alias (Unicode
		comparison mode)"
	theMethod := aBehavior
		rwCompiledMethodAt: theSelector
		environmentId:
			(methodsNotIdenticalDetail loadedMethod handle
				ifNil: [ 0 ]
				ifNotNil: [ :loadedHandle | loadedHandle environmentId ]).
	theMethod == methodsNotIdenticalDetail method
		ifFalse: [ 
			self
				error:
					'Invalid method audit details for repair of methodsNotIdentical and missingLoadedMethod audit error' ].
	(aBehavior isMeta
		ifTrue: [ loadedClass loadedClassMethods at: theSelector ifAbsent: [  ] ]
		ifFalse: [ loadedClass loadedInstanceMethods at: theSelector ifAbsent: [  ] ])
		ifNotNil: [ :loadedMethod | 
			loadedMethod == methodsNotIdenticalDetail loadedMethod
				ifFalse: [ 
					self
						error:
							'Invalid loaded method audit details for repair of methodsNotIdentical and missingLoadedMethod audit error' ].
			loadedMethod handle: theMethod.
			theMethod _origin: loadedMethod.
			repairedDetails
				add: methodsNotIdenticalDetail;
				add: (detailDict at: #'missingLoadedMethodDetail');
				yourself.
			self
				logMessage:
					'  Repair missing loaded method and nonidentical method: '
						, aBehavior printString , '>>' , theSelector , ' for package '
						, packageName ]
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairNonIdenticalMethod: auditDetail [
	"nonIdentical methods (because upgradeImage has removed and recompiled the 
		compiled method, leaving the loaded method referencing a dangling compiled 
		method reference) can be repaired by slicing the new compiled method into 
		the loaded method. The method to be loaded into the image, if the source of
		the new method doesn't match the source of the incoming method."

	self
		repairNonIdenticalMethodFor:
			auditDetail behavior printString , ' >> ' , auditDetail selector
		inClassNamed: auditDetail behavior theNonMetaClass name asString
		isMeta: auditDetail behavior isMeta
		inPackageNamed: auditDetail loadedMethod loadedPackage name
]

{ #category : 'repair' }
UpgradeRowanV3 >> repairNonIdenticalMethodFor: methodSpec inClassNamed: className isMeta: isMeta inPackageNamed: packageName [
	"nonIdentical methods (because upgradeImage has removed and recompiled the 
		compiled method, leaving the loaded method referencing a dangling compiled 
		method reference) can be repaired by slicing the new compiled method into 
		the loaded method. The method to be loaded into the image, if the source of
		the new method doesn't match the source of the incoming method."

	| loadedMethod loadedClass loadedPackage loadedProject selector theClass theBehavior oldCompiledMethod newCompiledMethod |
	selector := self selectorFromMethodSpec: methodSpec.
	loadedPackage := (self globalNamed: 'Rowan') image
		loadedPackageNamed: packageName.
	loadedClass := loadedPackage
		classOrExtensionForClassNamed: className
		ifAbsent: [ 
			self
				error:
					'  Could not repair  nonidentical method: ' , className
						,
							(isMeta
								ifTrue: [ ' class' ]
								ifFalse: [ '' ]) , '>>' , selector , ' for package ' , packageName
						, ' (No loaded class or loaded extension class found for '
						, className printString , ' in package ' , packageName , ')' ].
	loadedMethod := isMeta
		ifTrue: [ loadedClass loadedClassMethods at: selector ]
		ifFalse: [ loadedClass loadedInstanceMethods at: selector ].
	loadedProject := loadedMethod loadedProject.
	theClass := self globalNamed: className.
	theBehavior := isMeta
		ifTrue: [ theClass class ]
		ifFalse: [ theClass ].
	oldCompiledMethod := loadedMethod handle.
	"the method of the selector in the loaded method's environment, not a transient alias (Unicode
		comparison mode)"
	newCompiledMethod := theBehavior
		rwCompiledMethodAt: selector
		environmentId:
			(oldCompiledMethod
				ifNil: [ 0 ]
				ifNotNil: [ :loadedHandle | loadedHandle environmentId ]).

	newCompiledMethod == oldCompiledMethod
		ifTrue: [ 
			"confirm audit error"
			self
				logMessage:
					'identical compiled methods when non-identical compiled methods expected for '
						, className
						,
							(isMeta
								ifTrue: [ ' class >> ' ]
								ifFalse: [ ' >> ' ]) , selector printString , ' for package '
						, packageName , ' no repair necessary'.
			^ self ].

	oldCompiledMethod _origin: nil.
	loadedMethod handle: newCompiledMethod.
	newCompiledMethod _origin: loadedMethod.
	self
		logMessage:
			'  Repair nonidentical method: ' , theBehavior printString , '>>' , selector
				, ' for package ' , packageName.
	repairedCount := self repairedCount + 1.
]

{ #category : 'upgrade' }
UpgradeRowanV3 >> repairSummary [
	self logMessage: 'REPAIR SUMMARY'.
	self
		logMessage: 'Repaired ' , self repairedCount printString , ' audit failures'.
	self
		logMessage:
			'Repaired ' , self repairedByReload printString , ' by RELOAD audit failures'.
	self logMessage: 'Skipped ' , self skipCount printString , ' audit repairs'
]

{ #category : 'migrate rowan' }
UpgradeRowanV3 >> rowanMigrateTo [
	"RwLoadedPackage has a new instance variable loadedTraits, set up for migration but do not run the migration"

	| oldVersion |
	RwGsLoadedSymbolDictPackage
		compileMethod: self _migrateRowanMigrateFromMethodSource.
	oldVersion := RwGsLoadedSymbolDictPackage classHistory at: 1.
	oldVersion migrateTo: RwGsLoadedSymbolDictPackage.
	System commit.
	^ oldVersion
]

{ #category : 'upgrade rowan' }
UpgradeRowanV3 >> rowanProjectNames [
	"The list of projects that are managed in the Rowan repository"

	^ #('Rowan' 'STON' 'Cypress')
]

{ #category : 'repair' }
UpgradeRowanV3 >> rowanRepairClassesNotIdentical: auditDetail [
	"classes not identical when the loadedClass is referencing an older version of class whose shape 
		changed during upgradeImage of GemStone, can be repaired by adopting the class into a 
		package ... and when the definition for the new version of the class is loaded the class will be 
		moved to the correct package"

	self
		repairClassesNotIdentical: auditDetail loadedClass name
		inPackageNamed: auditDetail loadedClass loadedPackage name
]

{ #category : 'upgrade rowan' }
UpgradeRowanV3 >> rowanRepairMap [
	"List of audit errors that would be expected in Rowan code if methods were 
		removed from classes managed by Rowan without updating the Rowan 
		metadata, as happens during upgradeImage"

	| repairMap |
	repairMap := Dictionary new.
	repairMap
		at: #'classesNotIdentical' put: #'rowanRepairClassesNotIdentical:';
		at: #'methodsNotIdentical' put: #'repairNonIdenticalMethod:';
		at: #'differentMethodCategory' put: #'repairDifferentMethodCategory:';
		at: #'differentComment' put: #'repairedWhenDefinitionsReloaded:';
		at: #'differentCategory' put: #'repairedWhenDefinitionsReloaded:';
		at: #'missingCompiledMethod' put: #'repairMissingCompiledMethod:';
		at: #'missingLoadedMethod' put: #'repairMissingLoadedMethod:';
		at: #'missingCompiledMethodsForLoadedClassExtension'
			put: #'repairMissingCompiledMethod:';
		yourself.
	^ repairMap
]

{ #category : 'private' }
UpgradeRowanV3 >> selectorFromMethodSpec: methodSpec [
	| index |
	index := methodSpec indexOfSubCollection: ' >> ' startingAt: 1.
	^ (methodSpec copyFrom: index + 4 to: methodSpec size) asSymbol

]

{ #category : 'accessing' }
UpgradeRowanV3 >> shouldCommit [
	^ shouldCommit ifNil: [ shouldCommit := false ]
]

{ #category : 'accessing' }
UpgradeRowanV3 >> shouldCommit: object [
	shouldCommit := object
]

{ #category : 'accessing' }
UpgradeRowanV3 >> skip [
	^ skip ifNil: [ skip := true ]
]

{ #category : 'accessing' }
UpgradeRowanV3 >> skipCount [
	^ skipCount ifNil: [ skipCount := 0 ]

]

{ #category : 'repair' }
UpgradeRowanV3 >> skipRepair: auditDetail [
	skipCount := self skipCount + 1
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_0_5_migrateRowan [
	"Migrate instances of Rowan objects that have changed shape with this version of Rowan"

	"If you choose to combine the required Rowan migration with your own, then the your migration 
		should be performed at this point during the Rowan upgrae, and see migrateRowan for migration 
		pattern to be used for Rowan. The method selector _migrateRowanMigrateFromMethodSourceSelector
		should be removed from RwGsLoadedSymbolDictPackage after migration is complete."

	self logMessage: ' migrate Rowan'.
	self migrateRowan.
	self commit
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_1_repairRowanAuditFailures [
	"Use the Rowan project audit to repair the damaged Rowan metadata"

	self logMessage: ' repair ROWAN audit failures'.
	(self gemstoneVersion >= '3.7.2' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.2' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"New version of GsFileIn (again) ... old version added to ObsoleteClasses during upgradeImage. Cross project impacts, so to the disown now."
			((Rowan globalNamed: 'ObsoleteClasses')
				at: #'ObsoleteGsFileIn'
				ifAbsent: [  ])
				ifNotNil: [ :obsoleteGsFileInClass | 
					obsoleteGsFileInClass rowanProjectName ~= Rowan unpackagedName
						ifTrue: [ 
							self logMessage: 'Disown ObsoleteGsFileIn extensions methods from project Rowan'.
							Rowan packageTools disown
								disownClassExtensionMethodsInClass: obsoleteGsFileInClass
								forProjectNamed: 'Rowan' ] ] ].

	self auditForProjectsNamed: self rowanProjectNames.
	self logMessage: ' repairing ROWAN audit failures'.
	audit isEmpty
		ifFalse: [ 
			repairedCount := 0.
			self repairAuditFailures: self rowanRepairMap.
			self commit ].
	self
		logMessage:
			' ROWAN audit repair COMPLETE (' , repairedCount printString , ' repairs)'
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_2_repairGemstoneBaseAuditFailures [
	"Use the gemstoneBaseImage project audit to repair the damaged Rowan metadata"

	self logMessage: ' repair gemstoneBaseImage audit failures'.
	self auditForProjectsNamed: self gemstoneBaseProjectNames.
	self logMessage: ' repairing gemstoneBaseImage audit failures'.
	audit isEmpty
		ifFalse: [ 
			repairedCount := 0.
			self repairAuditFailures: self gemstoneBaseRepairMap.
			self commit ].
	self
		logMessage:
			' gemstoneBaseImage audit repair COMPLETE (' , repairedCount printString
				, ' repairs)'
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_3_repairCustomerAuditFailures [
	"Use the Rowan project audit to repair any damaged customer metadata, caused by the removal of base extension methods"

	self logMessage: ' repair CUSTOMER audit failures'.
	self auditForProjectsNamed: self customerProjectNames.
	self logMessage: ' repairing CUSTOMER audit failures'.
	audit isEmpty
		ifFalse: [ 
			repairedCount := 0.
			self repairAuditFailures: self customerRepairMap.
			self commit ].
	self
		logMessage:
			' CUSTOMER audit repair COMPLETE (' , repairedCount printString , ' repairs)'
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_4_reloadRowan [
	"Reload the Rowan project to repair those audit failures repaired by a reload"

	self logMessage: 'reload Rowan'.
	self reloadRowan.
	self updateRowanProjectCommitIds.
	self commit
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_5_reloadGemstoneBase [
	"Reload the gemstoneBaseImage project to repair those audit failures repaired by a reload and to install platform-specific changes"

	self logMessage: 'reload gemstoneBaseImage project'.
	self reloadGemstoneBase.
	self reloadGemStoneProjects.
	self updateGemStoneProjectCommitIds.
	self commit
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_6_reloadCustomer [
	"Reload the Customer projects to repair those audit failures repaired by a reload and to install platform-specific changes"

	self logMessage: 'reload Customer projects'.
	self reloadCustomer.
	self commit
]

{ #category : 'steps' }
UpgradeRowanV3 >> step_7_finalAudit [
	self logMessage: 'Final Audit'.
	self auditForProjectsNamed: (self globalNamed: 'Rowan') projectNames.
	self countAuditErrors.
	audit isEmpty
		ifFalse: [ 
			self
				error:
					'Final Audit did not run clean ... repair audit errors before proceeding' ]
]

{ #category : 'upgrade gemstoneBaseImage' }
UpgradeRowanV3 >> updateGemStoneProjectCommitIds [
	"extract the full SHA from the external.sha.txt file; and set the commit id using  the first 9 digits of the SHA"

	| projectSHAMap baseImageSHA |
	projectSHAMap := self readExternalProjectSHAS.
	baseImageSHA := self readBaseImageSHA.
	projectSHAMap at: 'gemstoneBaseImage' put: baseImageSHA.
	(self gemstoneBaseProjectNames copyWithout: 'UnPackaged')
		do: [ :projectName | 
			| project sha |
			project := Rowan projectNamed: projectName.
			sha := projectSHAMap at: projectName.
			project commitId: (sha copyFrom: 1 to: 9) ]
]

{ #category : 'upgrade rowan' }
UpgradeRowanV3 >> updateRowanProjectCommitIds [
	"extract the full SHA from the external.sha.txt file; and set the commit id using  the first 9 digits of the SHA"

	| projectSHAMap |
	projectSHAMap := self readExternalProjectSHAS.
	self rowanProjectNames
		do: [ :projectName | 
			| project sha shaProjectName |
			(projectName = 'STON' or: [ projectName = 'Cypress' ])
				ifTrue: [ shaProjectName := 'Rowan' ]
				ifFalse: [ shaProjectName := projectName ].
			project := Rowan projectNamed: projectName.
			sha := projectSHAMap at: shaProjectName.
			project commitId: (sha copyFrom: 1 to: 9) ]
]

{ #category : 'accessing' }
UpgradeRowanV3 >> upgradeFrom [
	upgradeFrom ifNil: [ self error: 'upgradeFrom must be defined' ].
	^ upgradeFrom
]

{ #category : 'accessing' }
UpgradeRowanV3 >> upgradeFrom: object [
	upgradeFrom := object
]

{ #category : 'upgrade UnPackaged' }
UpgradeRowanV3 >> upgradeUnPackagedProject [
	(self gemstoneVersion >= '3.7.0' asRwGemStoneVersionNumber
		and: [ self upgradeFrom asRwGemStoneVersionNumber < '3.7.0' asRwGemStoneVersionNumber ])
		ifTrue: [ 
			"The UnPackaged project references an ObsoleteFileLocator for projects home ... 
				need to patch it with an EnvironmentResolver"
			self logMessage: 'PATCHING UnPackaged project'.
			(Rowan projectNamed: 'UnPackaged') _loadedProject handle _projectRepository
				projectsHome: (FileLocator origin: #'ROWAN_PROJECTS_HOME') ]
]

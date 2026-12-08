"
RwProjectSpecificationV2 is a project specification that is use by Rowan V2 and Rowan V3 to specify project-specific attributes for Rowan.

Rowan 3 reads and writes projects that use this class.

methodSortOrder is `unicode`
"
Class {
	#name : 'RwProjectSpecificationV2',
	#superclass : 'RwSpecification',
	#instVars : [
		'specName',
		'projectName',
		'projectSpecPath',
		'componentsPath',
		'packagesPath',
		'projectsPath',
		'specsPath',
		'packageFormat',
		'packageConvention',
		'comment',
		'repoType',
		'loadedCommitId',
		'unicodeSource',
		'dependencies'
	],
	#category : 'Rowan-SpecificationsV2'
}

{ #category : 'accessing' }
RwProjectSpecificationV2 class >> label [
	^ 'project specification '
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> _dependencies [
	"direct access to IV ... used for copying"

	^ dependencies
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> _repoType [
	"direct access to IV ... used by ="

	^ repoType
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> _unicodeSource [
	"direct access to IV ... used for copying"

	^ unicodeSource
]

{ #category : 'private' }
RwProjectSpecificationV2 >> _validate [
	"ensure that the data structures within the receiver contain valid information:
		1. platform implementation is responsible for validating platform structures"

	#(#'componentsPath' #'packagesPath' #'projectsPath' #'specsPath' #'projectName' #'specName' #'projectSpecPath')
		do: [ :messageName | 
			(self perform: messageName)
				ifNil: [ 
					Error
						signal:
							'The instance variable ' , messageName asString printString , ' cannot be nil' ] ].
	^ true
]

{ #category : 'private' }
RwProjectSpecificationV2 >> _validatedDependenciesFrom: aCollectionOrNil [
	"Answer an Array of RwProjectDependency for the entries (RwProjectDependency or Dictionary) of
		aCollectionOrNil. An invalid entry or a repeated identity is an Error."

	| result identities |
	aCollectionOrNil isNil
		ifTrue: [ ^ #() ].
	identities := Set new.
	result := aCollectionOrNil
		collect: [ :each | 
			| dependency identity |
			dependency := (each isKindOf: RwProjectDependency)
				ifTrue: [ each ]
				ifFalse: [ RwProjectDependency fromSpec: each ].
			identity := dependency identity asLowercase.
			(identities includes: identity)
				ifTrue: [ self error: 'Duplicate dependency on ' , dependency identity printString ].
			identities add: identity.
			dependency ].
	^ result asArray
]

{ #category : 'comparing' }
RwProjectSpecificationV2 >> = anObject [
	| lazyEqual |
	^ self specName = anObject specName
		and: [ 
			self projectName = anObject projectName
				and: [ 
					self componentsPath = anObject componentsPath
						and: [ 
							self packageFormat = anObject packageFormat
								and: [ 
									self packageConvention = anObject packageConvention
										and: [ 
											self packagesPath = anObject packagesPath
												and: [ 
													self projectsPath = anObject projectsPath
														and: [ 
															self specsPath = anObject specsPath
																and: [ 
																	lazyEqual := self _repoType = anObject _repoType
																		or: [ self repoType = anObject repoType ].
																	lazyEqual
																		and: [ 
																			self comment = anObject comment
																				and: [ 
																					self loadedCommitId = anObject loadedCommitId
																						and: [ 
																							self unicodeSource = anObject unicodeSource
																								and: [ self _dependencies = anObject _dependencies ] ] ] ] ] ] ] ] ] ] ] ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> comment [
	^ comment ifNil: [ ^ '' ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> comment: aString [
	comment := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> componentsPath [

	^ componentsPath
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> componentsPath: aString [
	componentsPath := aString
]

{ #category : 'copying' }
RwProjectSpecificationV2 >> copyAsV3 [
	"copy all of the raw ivs from the receiver to an instance of RwProjectSpecificationV3"

	^ RwProjectSpecificationV3 new
		comment: self comment;
		componentsPath: self componentsPath;
		loadedCommitId: self loadedCommitId;
		packageConvention: self packageConvention;
		packageFormat: self packageFormat;
		packagesPath: self packagesPath;
		projectName: self projectName;
		projectSpecPath: self projectSpecPath;
		projectsPath: self projectsPath;
		_repoType: self _repoType;
		specName: self specName;
		specsPath: self specsPath;
		unicodeSource: self _unicodeSource;
		dependencies: self dependencies;
		yourself
]

{ #category : 'copying' }
RwProjectSpecificationV2 >> copyAsV4 [
	"copy all of the raw ivs from the receiver to an instance of RwProjectSpecificationV4 ... to conform to method sort order in tonel spec -- WARNING the method sort order of any existing tonel files may radically change"

	^ RwProjectSpecificationV4 new
		comment: self comment;
		componentsPath: self componentsPath;
		loadedCommitId: self loadedCommitId;
		packageConvention: self packageConvention;
		packageFormat: self packageFormat;
		packagesPath: self packagesPath;
		projectName: self projectName;
		projectSpecPath: self projectSpecPath;
		projectsPath: self projectsPath;
		_repoType: self _repoType;
		specName: self specName;
		specsPath: self specsPath;
		unicodeSource: self _unicodeSource;
		dependencies: self dependencies;
		yourself
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> dependencies [
	"The projects this project depends on, as an Array of RwProjectDependency. Empty when the project
		declares none. The entries are validated here, as they are when set, because a project.ston read
		from disk sets them directly: an invalid entry, or two with the same identity, is an Error."

	^ self _validatedDependenciesFrom: dependencies
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> dependencies: anArrayOfDependenciesOrNil [
	"An empty (or nil) collection is not written to the project specification. Each element is an
		RwProjectDependency or a Dictionary describing one. Two dependencies may not have the same
		identity (compared without regard to case)."

	| validated |
	(anArrayOfDependenciesOrNil isNil or: [ anArrayOfDependenciesOrNil isEmpty ])
		ifTrue: [ 
			dependencies := nil.
			^ self ].
	validated := self _validatedDependenciesFrom: anArrayOfDependenciesOrNil.
	dependencies := (validated collect: [ :each | each asSpec ]) asArray
]

{ #category : 'exporting' }
RwProjectSpecificationV2 >> exportTo: directoryReference [
	| filePath |
	filePath := self projectSpecPath
		ifNil: [ directoryReference / self specName , 'ston' ]
		ifNotNil: [ :path | directoryReference / path / self specName , 'ston' ].
	filePath
		writeStreamDo: [ :fileStream | 
			fileStream truncate.
			STON put: self copy initializeForExport onStreamPretty: fileStream ]
]

{ #category : 'comparing' }
RwProjectSpecificationV2 >> hash [
	| hashValue |
	hashValue := self specName hash.
	hashValue := hashValue bitXor: self projectName hash.
	hashValue := hashValue bitXor: self componentsPath hash.
	hashValue := hashValue bitXor: self packagesPath hash.
	hashValue := hashValue bitXor: self projectsPath hash.
	hashValue := hashValue bitXor: self specsPath hash.
	hashValue := hashValue bitXor: self _repoType hash.
	hashValue := hashValue bitXor: self comment hash.
	hashValue := hashValue bitXor: self packageFormat hash.
	hashValue := hashValue bitXor: self packageConvention hash.
	hashValue := hashValue bitXor: self loadedCommitId hash.
	hashValue := hashValue bitXor: self unicodeSource hash.
	hashValue := hashValue bitXor: self _dependencies hash.
	^ hashValue
]

{ #category : 'initialization' }
RwProjectSpecificationV2 >> initialize [
	super initialize.
	componentsPath := 'rowan/components'.
	packagesPath := 'rowan/src'.
	projectsPath := 'rowan/projects'.
	specsPath := 'rowan/specs'.
	projectSpecPath := 'rowan'.
	specName := 'project'.
	comment := ''
]

{ #category : 'initialization' }
RwProjectSpecificationV2 >> initializeForExport [
	"if spec is to be exported, clear out any of the fields that represent local disk state"

	super initializeForExport.
	projectName := loadedCommitId := repoType := nil
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> loadedCommitId [
	^ loadedCommitId ifNil: [ '' ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> loadedCommitId: aCommitId [
	loadedCommitId := aCommitId
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> methodSortOrder [
	"methods in tonel projects will be sorted in unicode sort order"

	^ 'unicode'
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packageConvention [
	^ packageConvention ifNil: [ 'RowanHybrid' ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packageConvention: aString [
	"
		RowanHybrid	- [default] Class category is package name, method protocol with leading $* is case insensitive package name
		Monticello		- Class category is package name, method protocol with leading $* begins with case insensitive package name
		Rowan			- Class category and method protocol are not overloaded with packaging information
	"

	packageConvention := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packageFormat [
	^ self packageFormatIfAbsent: [ 'tonel' ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packageFormat: aString [
	"answers the format, or signals an error naming the formats that are loaded"
	RwPackageFormat named: aString.
	packageFormat := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packageFormatIfAbsent: absentBlock [
	^ packageFormat ifNil: absentBlock
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packagesPath [

	^ packagesPath
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> packagesPath: aString [
	packagesPath := aString
]

{ #category : 'printing' }
RwProjectSpecificationV2 >> printOn: aStream [

	super printOn: aStream.
	aStream
		nextPutAll: ' for ';
		nextPutAll: (self specName ifNil: ['nil'])
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectName [

	^ projectName
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectName: aString [
	projectName := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectsPath [

	^ projectsPath
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectsPath: aString [
	projectsPath := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectSpecPath [

	^ projectSpecPath
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectSpecPath: aStringOrNil [
	"nil value indicates projectSpec file is in repository root directory"

	projectSpecPath := aStringOrNil
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectVersion [
	^ nil
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> projectVersion: aStringOrVersion [
	"noop for now"
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> repoType [
	^ repoType ifNil: [ repoType := #disk ]
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> repoType: aSymbol [
	"#disk, #git or #none"

	(#(#'disk' #'git' #'none') includes: aSymbol asSymbol)
		ifFalse: [ self error: 'Unknown repo type ' , aSymbol asSymbol printString ].
	^ repoType := aSymbol asSymbol
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> specName [

	^ specName
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> specName: aString [
	specName := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> specsPath [

	^ specsPath
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> specsPath: aString [
	specsPath := aString
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> unicodeSource [
	"When true, Rowan reads the project's method sources and class comments as Unicode strings, as
		topaz does when filing in with `fileformat utf8`, so their string literals compile as Unicode
		strings. When false (the default) they are read as String."

	^ unicodeSource == true
]

{ #category : 'accessing' }
RwProjectSpecificationV2 >> unicodeSource: aBooleanOrNil [
	"nil (or false) is not written to the project specification"

	unicodeSource := aBooleanOrNil == true
		ifTrue: [ true ]
		ifFalse: [ nil ]
]

{ #category : 'v2 vs v3' }
RwProjectSpecificationV2 >> useV3ComponentClasses [

	^ false
]

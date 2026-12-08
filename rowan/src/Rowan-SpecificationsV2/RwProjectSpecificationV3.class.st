"
RwProjectSpecificationV3 is a project specification that is use by Rowan V3 to specify project-specific attributes for Rowan.

Rowan versions 3.0.0 through 3.3.0 use this class.  Methods in tonel packages are sorted using unicode sort order
"
Class {
	#name : 'RwProjectSpecificationV3',
	#superclass : 'RwProjectSpecificationV2',
	#instVars : [
		'projectVersion'
	],
	#category : 'Rowan-SpecificationsV2'
}

{ #category : 'private' }
RwProjectSpecificationV3 >> _projectVersion: anObject [
	"set iv without error checking ... used by copyAsV4"

	projectVersion := anObject
]

{ #category : 'private' }
RwProjectSpecificationV3 >> _repoType: anObject [
	"set iv without error checking ... used by copyAsV4 and copyAsV3"

	repoType := anObject
]

{ #category : 'comparing' }
RwProjectSpecificationV3 >> = anObject [
	^ super = anObject and: [ self projectVersion = anObject projectVersion ]
]

{ #category : 'copying' }
RwProjectSpecificationV3 >> copyAsV3 [
	"copy all of the raw ivs from the receiver to an instance of RwProjectSpecificationV3 ..."

	^ super copyAsV3
		_projectVersion:
				(self instVarAt: (self class allInstVarNames indexOf: #'projectVersion'));
		yourself
]

{ #category : 'copying' }
RwProjectSpecificationV3 >> copyAsV4 [
	"copy all of the raw ivs from the receiver to an instance of RwProjectSpecificationV4 ... to conform to method sort order in tonel spec -- WARNING the method sort order of any existing tonel files may radically change"

	^ super copyAsV4
		_projectVersion:
				(self instVarAt: (self class allInstVarNames indexOf: #'projectVersion'));
		yourself
]

{ #category : 'comparing' }
RwProjectSpecificationV3 >> hash [
	| hashValue |
	hashValue := self specName hash.
	hashValue := hashValue bitXor: self projectName hash.
	hashValue := hashValue bitXor: projectVersion hash.
	hashValue := hashValue bitXor: self componentsPath hash.
	hashValue := hashValue bitXor: self packagesPath hash.
	hashValue := hashValue bitXor: self projectsPath hash.
	hashValue := hashValue bitXor: self specsPath hash.
	hashValue := hashValue bitXor: self _repoType hash.
	hashValue := hashValue bitXor: self comment hash.
	hashValue := hashValue bitXor: self packageFormat hash.
	hashValue := hashValue bitXor: self packageConvention hash.
	hashValue := hashValue bitXor: self loadedCommitId hash.
	^ hashValue
]

{ #category : 'initialization' }
RwProjectSpecificationV3 >> initialize [
	"for v3, packageConvention and packageForm is explicit and the default location of the packages directory is the root of the project tree ... keep the Rowan meta data isolated in the rowan directory"

	super initialize.
	packagesPath := 'src'.
	projectVersion := '1.0.0'.
	packageConvention := 'RowanHybrid'.
	packageFormat := 'tonel'
]

{ #category : 'ston' }
RwProjectSpecificationV3 >> instVarNamesInOrderForSton [
	^ #(#'specName' #'projectName' #'projectVersion' #'projectSpecPath' #'componentsPath' #'packagesPath' #'projectsPath' #'specsPath' #'packageFormat' #'packageConvention' #'comment' #'repoType' #'loadedCommitId' #'unicodeSource' #'dependencies')
]

{ #category : 'accessing' }
RwProjectSpecificationV3 >> projectVersion [
	^ projectVersion
		ifNotNil: [ :str | str asRwSemanticVersionNumber ]
		ifNil: [ '0.0.0' asRwSemanticVersionNumber ]
]

{ #category : 'accessing' }
RwProjectSpecificationV3 >> projectVersion: aStringOrVersionOrNil [
	aStringOrVersionOrNil
		ifNil: [ projectVersion := nil ]
		ifNotNil: [ 
			aStringOrVersionOrNil asRwSemanticVersionNumber.	"expect an error if aStringOrVersion is not a valid semantic version number"
			projectVersion := aStringOrVersionOrNil asString ]
]

{ #category : 'v2 vs v3' }
RwProjectSpecificationV3 >> useV3ComponentClasses [

	^ true
]

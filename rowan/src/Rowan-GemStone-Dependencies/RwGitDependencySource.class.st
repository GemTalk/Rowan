"
The dependency source for dependencies in git repositories, shelling out to git through Rowan gitTools.

Each dependency with a #url has a bare clone at <cacheRoot>/repos/<identity>.git, cloned the first time it is asked for and fetched (branches and tags) once per instance of this source. Its versions are its tags that name a version (see RwVersionRequirement class >> versionFromTag:). Its own dependencies at a commit are read from that commit's rowan/project.ston, else project.ston, with git show, without a checkout. A checkout of a commit is a detached worktree of the bare clone at <cacheRoot>/checkouts/<identity>-<first 12 of the commit>.

cacheRoot defaults to $ROWAN_PROJECTS_HOME/.rowan-dependencies. Nothing else under ROWAN_PROJECTS_HOME is read or changed, so a developer's own clones there are left alone.

A dependency with a #localPath is the directory it names, resolved against projectRoot (the top-level project's root) when it is relative, used as it is: it has no versions or commits.
"
Class {
	#name : 'RwGitDependencySource',
	#superclass : 'RwDependencySource',
	#instVars : [
		'cacheRoot',
		'projectRoot',
		'fetched'
	],
	#category : 'Rowan-GemStone-Dependencies'
}

{ #category : 'instance creation' }
RwGitDependencySource class >> new [

	^ self basicNew initialize

]

{ #category : 'accessing' }
RwGitDependencySource >> cacheRoot [
	"The directory holding the bare clones and checkouts of dependencies"

	^ cacheRoot ifNil: [ cacheRoot := (FileLocator origin: #'ROWAN_PROJECTS_HOME') asFileReference / '.rowan-dependencies' ]

]

{ #category : 'accessing' }
RwGitDependencySource >> cacheRoot: aDirectory [

	cacheRoot := aDirectory asFileReference

]

{ #category : 'accessing' }
RwGitDependencySource >> checkoutFor: aDependency commit: aCommitString [
	"A detached worktree of the dependency's bare clone, made once per commit and reused while it is still at that commit"

	| repository commit checkout |
	aDependency url ifNil: [ ^ self localDirectoryFor: aDependency ].
	repository := self repositoryFor: aDependency.
	commit := self commitFor: aDependency ref: aCommitString.
	checkout := self cacheRoot / 'checkouts' / (aDependency identity , '-' , (commit copyFrom: 1 to: 12)).
	checkout exists
		ifTrue: [
			([ (self git: 'rev-parse HEAD' workTree: checkout) trimBoth ] on: Error do: [ :ex | ex return: nil ]) = commit
				ifTrue: [ ^ checkout ].
			checkout ensureDeleteAll ].
	checkout parent ensureCreateDirectory.
	self git: 'worktree prune' repository: repository.
	self git: 'worktree add --detach -- ' , (self quoted: checkout pathString) , ' ' , commit repository: repository.
	^ checkout

]

{ #category : 'accessing' }
RwGitDependencySource >> commitFor: aDependency ref: aBranchOrCommitString [
	"Answer the full sha of the commit that aBranchOrCommitString names. A local dependency has no commits: answer nil."

	| repository commit |
	aDependency url ifNil: [ ^ nil ].
	(aBranchOrCommitString isEmpty or: [ aBranchOrCommitString first = $- ])
		ifTrue: [ ^ self error: aBranchOrCommitString printString , ' is not a ref of ' , aDependency identity printString ].
	repository := self repositoryFor: aDependency.
	commit := [ self git: 'rev-parse --verify --quiet ' , (self quoted: aBranchOrCommitString , '^{commit}') repository: repository ]
		on: Error
		do: [ :ex | ex return: nil ].
	commit ifNil: [ ^ self error: aBranchOrCommitString printString , ' names no commit of ' , aDependency identity printString ].
	^ commit trimBoth

]

{ #category : 'private' }
RwGitDependencySource >> git: argsString repository: aDirectory [
	"Run git on the bare repository aDirectory"

	^ Rowan gitTools performOnServer: 'set -e; git --git-dir ' , (self quoted: aDirectory pathString) , ' ' , argsString

]

{ #category : 'private' }
RwGitDependencySource >> git: argsString workTree: aDirectory [
	"Run git in the working tree aDirectory"

	^ Rowan gitTools performOnServer: 'set -e; git -C ' , (self quoted: aDirectory pathString) , ' ' , argsString

]

{ #category : 'initialization' }
RwGitDependencySource >> initialize [

	fetched := Set new

]

{ #category : 'private' }
RwGitDependencySource >> localDirectoryFor: aDependency [

	| path |
	path := aDependency localPath.
	(path notEmpty and: [ path first = $/ ])
		ifTrue: [ ^ path asFileReference ].
	projectRoot
		ifNil: [ self error: 'Cannot find the local dependency ' , path printString , ' without the root of the project that depends on it' ].
	^ (projectRoot resolveString: path) canonicalize

]

{ #category : 'accessing' }
RwGitDependencySource >> projectDependenciesFor: aDependency commit: aCommitString [
	"Read from rowan/project.ston, else project.ston, at aCommitString (or, for a local dependency, in its directory). Answer an empty Array if there is neither."

	| repository commit names specFile |
	aDependency url ifNil: [ ^ self projectDependenciesIn: (self localDirectoryFor: aDependency) ].
	repository := self repositoryFor: aDependency.
	commit := self commitFor: aDependency ref: aCommitString.
	names := (self git: 'ls-tree --name-only ' , commit , ' -- rowan/project.ston project.ston' repository: repository)
		subStrings: (String with: Character lf with: Character cr).
	specFile := #('rowan/project.ston' 'project.ston') detect: [ :each | names includes: each ] ifNone: [ ^ #() ].
	^ ((STON fromString: (self git: 'show ' , (self quoted: commit , ':' , specFile) repository: repository))
		initializeForImport;
		yourself) dependencies asArray

]

{ #category : 'private' }
RwGitDependencySource >> projectDependenciesIn: aDirectory [

	| specFile |
	specFile := { (aDirectory / 'rowan' / 'project.ston'). (aDirectory / 'project.ston') }
		detect: [ :each | each exists ]
		ifNone: [ ^ #() ].
	^ (RwSpecification fromFile: specFile pathString) dependencies asArray

]

{ #category : 'accessing' }
RwGitDependencySource >> projectRoot [
	"The root directory of the top-level project, against which relative local paths are resolved"

	^ projectRoot

]

{ #category : 'accessing' }
RwGitDependencySource >> projectRoot: aDirectory [

	projectRoot := aDirectory asFileReference

]

{ #category : 'private' }
RwGitDependencySource >> quoted: aString [
	"aString quoted for the shell"

	^ '''' , (aString copyReplaceAll: '''' with: '''\''''') , ''''

]

{ #category : 'private' }
RwGitDependencySource >> repositoryFor: aDependency [
	"Answer the bare clone of aDependency, cloning it if there is none, and fetching its branches and tags the first time it is asked for"

	| repository |
	repository := self cacheRoot / 'repos' / (aDependency identity , '.git').
	repository exists
		ifFalse: [
			repository parent ensureCreateDirectory.
			Rowan gitTools
				performOnServer:
					'set -e; git clone --quiet --bare -- ' , (self quoted: aDependency url) , ' ' , (self quoted: repository pathString).
			fetched add: aDependency identity asLowercase ].
	(fetched includes: aDependency identity asLowercase)
		ifFalse: [
			self
				git:
					'fetch --quiet --prune --tags --force -- ' , (self quoted: aDependency url) , ' ' , (self quoted: '+refs/heads/*:refs/heads/*')
				repository: repository.
			fetched add: aDependency identity asLowercase ].
	^ repository

]

{ #category : 'accessing' }
RwGitDependencySource >> versionsFor: aDependency [
	"The tags that name a version, oldest version first. An annotated tag answers the commit it tags. A local dependency has none."

	| repository versions |
	aDependency url ifNil: [ ^ #() ].
	repository := self repositoryFor: aDependency.
	versions := OrderedCollection new.
	((self git: 'for-each-ref --format=' , (self quoted: '%(objectname) %(*objectname) %(refname)') , ' refs/tags' repository: repository)
		subStrings: (String with: Character lf with: Character cr))
		do: [ :line |
			| fields version |
			fields := (line subStrings: ' ') reject: [ :each | each isEmpty ].
			fields size >= 2
				ifTrue: [
					version := RwVersionRequirement versionFromTag: (fields last copyFrom: 'refs/tags/' size + 1 to: fields last size).
					version ifNotNil: [ versions add: { version. (fields at: fields size - 1) } ] ] ].
	^ (versions asSortedCollection: [ :a :b | a first <= b first ]) asArray

]

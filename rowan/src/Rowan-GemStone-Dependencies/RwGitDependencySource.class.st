"
The dependency source for dependencies in git repositories, shelling out to git through Rowan gitTools.

Each dependency with a #url has a bare clone at <cacheRoot>/repos/<identity>-<first 12 of the sha256 of its url>.git, so that a project and its fork (one identity, two urls) never share tags. It is cloned the first time it is asked for and fetched (branches and tags, pruning those deleted upstream) once per instance of this source. Its versions are its tags that name a version (see RwVersionRequirement class >> versionFromTag:). Its own dependencies at a commit are read from that commit's rowan/project.ston, else project.ston, with git show, without a checkout. A checkout of a commit is a detached worktree of the bare clone at <cacheRoot>/checkouts/<identity>-<first 12 of the commit>.

Each repository is fetched at most once per instance: use one instance for a whole resolve, so every question in it sees the same tags and branches, and a new instance to see what has been pushed since.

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
	"A detached worktree of the dependency's bare clone, made once per commit and reused while it is still at that commit. A checkout with local changes is an error."

	| repository commit checkout |
	aDependency url ifNil: [ ^ self localDirectoryFor: aDependency ].
	repository := self repositoryFor: aDependency.
	commit := self commitFor: aDependency ref: aCommitString.
	checkout := self cacheRoot / 'checkouts' / (aDependency identity , '-' , (commit copyFrom: 1 to: 12)).
	checkout exists
		ifTrue: [
			"local changes in a checkout are neither loaded nor thrown away"
			([ (self git: 'status --porcelain' workTree: checkout) trimBoth ] on: Error do: [ :ex | ex return: '' ]) isEmpty
				ifFalse: [
					^ self
						error:
							'The checkout of dependency ' , aDependency identity , ' at ' , checkout pathString
								, ' has local changes; commit them elsewhere or remove the checkout' ].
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
RwGitDependencySource >> dependenciesFromSpecification: aSpecification [
	"The dependencies of aSpecification, read from a project.ston; signal an Error if it is not a project specification"

	(aSpecification isKindOf: RwProjectSpecificationV2)
		ifFalse: [ ^ self error: 'it is not a project specification, but ' , aSpecification printString ].
	^ (aSpecification
		initializeForImport;
		yourself) dependencies asArray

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

{ #category : 'testing' }
RwGitDependencySource >> holdsCheckout: aDirectory [
	"True when aDirectory is under <cacheRoot>/checkouts"

	^ aDirectory asFileReference pathString beginsWith: (self cacheRoot / 'checkouts') pathString , '/'

]

{ #category : 'initialization' }
RwGitDependencySource >> initialize [

	fetched := Set new

]

{ #category : 'private' }
RwGitDependencySource >> isBareRepository: aDirectory [

	^ [ (self git: 'rev-parse --is-bare-repository' repository: aDirectory) trimBoth = 'true' ]
		on: Error
		do: [ :ex | ex return: false ]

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

	| repository commit names specFile failure dependencies |
	aDependency url ifNil: [ ^ self projectDependenciesIn: (self localDirectoryFor: aDependency) of: aDependency ].
	repository := self repositoryFor: aDependency.
	commit := self commitFor: aDependency ref: aCommitString.
	names := (self git: 'ls-tree --name-only ' , commit , ' -- rowan/project.ston project.ston' repository: repository)
		subStrings: (String with: Character lf with: Character cr).
	specFile := #('rowan/project.ston' 'project.ston') detect: [ :each | names includes: each ] ifNone: [ ^ #() ].
	failure := nil.
	dependencies := [ self dependenciesFromSpecification: (STON fromString: (self git: 'show ' , (self quoted: commit , ':' , specFile) repository: repository)) ]
		on: Error
		do: [ :ex | 
			failure := ex description.
			ex return: nil ].
	failure ifNotNil: [ ^ self error: 'Cannot read ' , specFile , ' of ' , aDependency identity , ' at ' , commit , ': ' , failure ].
	^ dependencies

]

{ #category : 'private' }
RwGitDependencySource >> projectDependenciesIn: aDirectory of: aDependency [

	| specFile failure dependencies |
	specFile := { (aDirectory / 'rowan' / 'project.ston'). (aDirectory / 'project.ston') }
		detect: [ :each | each exists ]
		ifNone: [ ^ #() ].
	failure := nil.
	dependencies := [ self dependenciesFromSpecification: (RwSpecification fromFile: specFile pathString) ]
		on: Error
		do: [ :ex | 
			failure := ex description.
			ex return: nil ].
	failure ifNotNil: [ ^ self error: 'Cannot read ' , specFile pathString , ' of ' , aDependency identity , ': ' , failure ].
	^ dependencies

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
RwGitDependencySource >> repositoryDirectoryFor: aDependency [
	"The directory of aDependency's bare clone, named for its identity and its url"

	^ self cacheRoot / 'repos' / (aDependency identity , '-' , (aDependency url asSha256String copyFrom: 1 to: 12) , '.git')

]

{ #category : 'private' }
RwGitDependencySource >> repositoryFor: aDependency [
	"Answer the bare clone of aDependency, cloning it if there is none, and fetching its branches and tags the first time it is asked for"

	| repository temporary failure |
	repository := self repositoryDirectoryFor: aDependency.
	(fetched includes: aDependency url)
		ifTrue: [ ^ repository ].
	(repository exists and: [ (self isBareRepository: repository) not ])
		ifTrue: [ repository ensureDeleteAll ].
	temporary := repository parent / (repository basename , '.tmp').
	failure := nil.
	[ 
	repository exists
		ifTrue: [ 
			self
				git:
					'fetch --quiet --prune --force -- ' , (self quoted: aDependency url) , ' ' , (self quoted: '+refs/heads/*:refs/heads/*') , ' '
						, (self quoted: '+refs/tags/*:refs/tags/*')
				repository: repository ]
		ifFalse: [ 
			"clone beside the repository and rename it when done, so that an interrupted clone is not mistaken for one"
			temporary ensureDeleteAll.
			repository parent ensureCreateDirectory.
			Rowan gitTools
				performOnServer:
					'set -e; git clone --quiet --bare -- ' , (self quoted: aDependency url) , ' ' , (self quoted: temporary pathString).
			temporary copy renameTo: repository basename	"renameTo: changes its receiver to the new name" ] ]
		on: Error
		do: [ :ex | 
			failure := ex description.
			ex return: nil ].
	temporary ensureDeleteAll.
	failure ifNotNil: [ ^ self error: 'Cannot fetch dependency ' , aDependency identity , ' from ' , aDependency url , ': ' , failure ].
	fetched add: aDependency url.
	^ repository

]

{ #category : 'accessing' }
RwGitDependencySource >> versionsFor: aDependency [
	"The tags that name a version, oldest version first, one pair per version. An annotated tag answers the commit it tags. Two tags for one version (such as 1.1.0 and v1.1.0) are answered once if they tag the same commit, and are an error if they do not. A local dependency has none."

	| repository tagged |
	aDependency url ifNil: [ ^ #() ].
	repository := self repositoryFor: aDependency.
	tagged := Dictionary new.	"version printString -> { version. commit. tag }"
	((self git: 'for-each-ref --format=' , (self quoted: '%(objectname) %(*objectname) %(refname)') , ' refs/tags' repository: repository)
		subStrings: (String with: Character lf with: Character cr))
		do: [ :line |
			| fields tag version commit |
			fields := (line subStrings: ' ') reject: [ :each | each isEmpty ].
			fields size >= 2
				ifTrue: [
					tag := fields last copyFrom: 'refs/tags/' size + 1 to: fields last size.
					commit := fields at: fields size - 1.
					version := RwVersionRequirement versionFromTag: tag.
					version
						ifNotNil: [
							(tagged at: version printString ifAbsent: [ nil ])
								ifNil: [ tagged at: version printString put: { version. commit. tag } ]
								ifNotNil: [ :other |
									(other at: 2) = commit
										ifFalse: [
											^ self
												error:
													'Dependency ' , aDependency identity , ' has the tags ' , (other at: 3) , ' (' , (other at: 2) , ') and ' , tag , ' ('
														, commit , ') for the same version ' , version printString ] ] ] ] ].
	^ ((tagged values collect: [ :each | { each first. each at: 2 } ]) asSortedCollection: [ :a :b | a first <= b first ]) asArray

]

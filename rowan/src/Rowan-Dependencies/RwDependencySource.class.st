"
Abstract. A place a dependency resolver asks about the projects a project depends on: which versions of a dependency exist, which commit a branch or other ref names, what a dependency itself depends on at a commit, and a checkout of a commit to load from.

Every message takes the RwProjectDependency being asked about. Versions are RwSemanticVersionNumbers and commits are Strings (full shas for git).

See RwGitDependencySource (git repositories, in Rowan-GemStone-Dependencies) and RwFakeDependencySource (an in-memory table, for resolver tests).
"
Class {
	#name : 'RwDependencySource',
	#superclass : 'Object',
	#category : 'Rowan-Dependencies'
}

{ #category : 'accessing' }
RwDependencySource >> checkoutFor: aDependency commit: aCommitString [
	"Answer the directory (a FileReference) of a checkout of exactly aCommitString of aDependency"

	^ self subclassResponsibility

]

{ #category : 'accessing' }
RwDependencySource >> commitFor: aDependency ref: aBranchOrCommitString [
	"Answer the commit that aBranchOrCommitString (a branch, tag or commit) names in aDependency. Signal an Error if it names none."

	^ self subclassResponsibility

]

{ #category : 'testing' }
RwDependencySource >> holdsCheckout: aDirectory [
	"True when aDirectory is a checkout the receiver made (see checkoutFor:commit:), so a project loaded from it was loaded as a dependency"

	^ false

]

{ #category : 'accessing' }
RwDependencySource >> projectDependenciesFor: aDependency commit: aCommitString [
	"Answer aDependency's own dependencies at aCommitString: an Array of RwProjectDependency, empty when it declares none"

	^ self subclassResponsibility

]

{ #category : 'accessing' }
RwDependencySource >> versionsFor: aDependency [
	"Answer the versions of aDependency, oldest first: an Array of two-element Arrays, each an RwSemanticVersionNumber and the commit (a String) it names"

	^ self subclassResponsibility

]

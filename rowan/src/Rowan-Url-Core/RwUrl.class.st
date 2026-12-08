"
A Uniform Resource Locator.  It specifies the location of a document on the Internet.  The base class is abstract; child classes break different types of URLs down in ways appropriate for that type.

The classes in this hierarchy:

RwUrl
 RwFileUrl
  RwCypressUrl
  RwFiletreeUrl
   RwTonelUrl
  RwGithubUrl
 RwGenericUrl
 RwHierarchicalUrl
  RwSmalltalkRepositoryUrl
   RwGitFileTreeUrl

are specificaly designed for parsing URLS for Rowan source code repositories:

 file:/opt/git/shared/repos/rowan/sample/repository
 http://gsdevkit.github.io/GsDevKit_home/rowan/Sample.ston
 https://raw.githubusercontent.com/dalehenrich/sample/master/specs/Sample.ston

 github://GsDevKit/GsDevKit:master/repository
 filetree:///opt/git/shared/repos/rowan/sample/repository
 tonel:/opt/git/shared/repos/rowan/sample/repository
 gitfiletree://gitlab.com/GsDevKit/GsDevKit:master/repository

 cypress:/opt/git/shared/repos/rowan/sample/repository/
 smalltalk://dkh:pass@gitlab.ferlicot.fr:3456/Projet/Bazard:dev/src
 smalltalk://git@git.gemtalksystems.com/btree340:dev/repository
 smalltalk://git@github.com/GsDevKit/GsDevKit:350/repository
 smalltalk://github.com/GsDevKit/GsDevKit:350/repository


The file:, http: and https: schemes should conform to the standard specs. ZnUrl is used for parsing http: and https: urls.

The github:, filetree:, gitfiletree: and tonel: schemes are supported for backward compatibility with schemes that have historically been used to identify Metacello repository urls.

The cypress: and smalltalk: schemes are new and intended to be used moving forward with Metacello and Rowan.

The cypress: url is used to indicate that path to a Cypress-style repository, i.e., a disk-based format for storing Smalltalk packages in filetree or tonel format. A cypress: url does not define the specific repository type (filetree or tonel). The type of the repository is encoded in a .filetree file located in the directory specified by pathString of the url.

The smalltalk: scheme is based on Thierry Goubier's gitfiletree url[1]. The original github: scheme cannot be used for arbitrary git servers or git servers using non-standard ports or requiring usernames and passwords. Thierry's scheme handles the full range of possibilites.

[1] https://github.com/dalehenrich/filetree/blob/734eed46ea57ebf5e24e5d935768bd49727fc22f/repository/MonticelloFileTree-Git.package/MCFileTreeGitRepository.class/class/basicFromUrl..st
"
Class {
	#name : 'RwUrl',
	#superclass : 'Object',
	#instVars : [
		'fragment'
	],
	#category : 'Rowan-Url-Core'
}

{ #category : 'instance creation' }
RwUrl class >> fromString: aString [
  "Return a URL from a string and handle
	a String without a scheme as a HttpUrl."

  "RwUrl fromString: 'http://chaos.resnet.gatech.edu:8000/docs/java/index.html?A%20query%20#part'"

  "RwUrl fromString: 'msw://chaos.resnet.gatech.edu:9000/testbook?top'"

  "RwUrl fromString: 'telnet:chaos.resnet.gatech.edu'"

  "RwUrl fromString: 'file:/etc/passwd'"

  | remainder index scheme fragment newUrl |
  remainder := aString trimSeparators.
  index := remainder indexOf: $#.
  index > 0
    ifTrue: [ 
      "extract the fragment, if any"
      fragment := remainder copyFrom: index + 1 to: remainder size.
      remainder := remainder copyFrom: 1 to: index - 1 ].
  scheme := self schemeNameForString: remainder.
  newUrl := (self urlClassForScheme: scheme) new
    privateInitializeFromText: remainder.
  newUrl privateFragment: fragment.
  ^ newUrl
]

{ #category : 'constants' }
RwUrl class >> schemeName [

	"When searching for a class to handle a particular scheme, make sure that Url classes never match by default. This is so that abstract Url classes e.g. HierarchicalUrl can be iterated over, but will not be selected"

	^ #'none'
]

{ #category : 'parsing' }
RwUrl class >> schemeNameForString: aString [
	"Get the scheme name from a string, or return nil if it's not specified. 
	Used in internal parsing routines - an outsider may as well use asUrl. 
	Return scheme in lowercases."
	
	"Url schemeNameForString: 'http://www.yahoo.com'"
	"Url schemeNameForString: '/etc/passwed'"
	"Url schemeNameForString: '/etc/testing:1.2.3'"

	| index schemeName |
	index := aString indexOf: $: ifAbsent: [^ nil].
	schemeName := aString copyFrom: 1 to: index - 1.
	(schemeName allSatisfy: [:each | each isLetter]) ifFalse: [^ nil].
	^ schemeName asLowercase

]

{ #category : 'parsing' }
RwUrl class >> urlClassForScheme: scheme [
	"explicitly list the classes to be matched: https://github.com/dalehenrich/Rowan/issues/211"

	^ {RwFileUrl.
	RwHierarchicalUrl.
	RwHttpUrl.
	RwHttpsUrl}
		detect: [ :urlClass | urlClass schemeName = scheme ]
		ifNone: [ RwGenericUrl ]
]

{ #category : 'converting' }
RwUrl >> asRwRepository [
  "return a platform appropriate repository for the repository identified in the receiver"

  ^ self subclassResponsibility: #'asRwRepository'
]

{ #category : 'converting' }
RwUrl >> asRwUrl [
  ^ self
]

{ #category : 'converting' }
RwUrl >> asString [

	^self printString

]

{ #category : 'converting' }
RwUrl >> asUrl [
	^self

]

{ #category : 'accessing' }
RwUrl >> authority [
	^''

]

{ #category : 'fragment' }
RwUrl >> fragment [
	^fragment

]

{ #category : 'private' }
RwUrl >> isPercentEscapeIn: aString at: pos [
	"Answer whether aString has a %XX escape, a % followed by two hex digits, at pos."

	^ pos + 2 <= aString size
		and: [ 
			(aString at: pos) = $%
				and: [ 
					((aString at: pos + 1) asUppercase digitValueInRadix: 16) notNil
						and: [ ((aString at: pos + 2) asUppercase digitValueInRadix: 16) notNil ] ] ]
]

{ #category : 'private' }
RwUrl >> nextPutPercentEscapes: escapes on: aStream [
	"escapes is a run of %XX escapes. Put on aStream the characters whose UTF-8
	encoding the escaped bytes are. Put each escape that is not part of a
	well-formed UTF-8 sequence on aStream as it is."

	| bytes i |
	bytes := ByteArray new: escapes size // 3.
	1 to: bytes size do: [ :k | 
		bytes
			at: k
			put:
				((escapes at: k * 3 - 1) asUppercase digitValueInRadix: 16) * 16
					+ ((escapes at: k * 3) asUppercase digitValueInRadix: 16) ].
	i := 1.
	[ i <= bytes size ]
		whileTrue: [ 
			| lead n decoded |
			lead := bytes at: i.
			n := lead < 16rC0
				ifTrue: [ 1 ]
				ifFalse: [ 
					lead < 16rE0
						ifTrue: [ 2 ]
						ifFalse: [ 
							lead < 16rF0
								ifTrue: [ 3 ]
								ifFalse: [ 4 ] ] ].
			decoded := i + n - 1 <= bytes size
				ifTrue: [ 
					[ (bytes copyFrom: i to: i + n - 1) decodeFromUTF8ToString ]
						on: ArgumentError
						do: [ :ex | nil ] ].
			decoded
				ifNil: [ 
					aStream nextPutAll: (escapes copyFrom: i * 3 - 2 to: i * 3).
					i := i + 1 ]
				ifNotNil: [ 
					aStream nextPutAll: decoded.
					i := i + n ] ]
]

{ #category : 'printing' }
RwUrl >> printOn: aStream [

	^self subclassResponsibility: #printOn:

]

{ #category : 'fragment' }
RwUrl >> privateFragment: aString [
	fragment := aString

]

{ #category : 'parsing' }
RwUrl >> privateInitializeFromText: aString [

	^self subclassResponsibility: #privateInitializeFromText:

]

{ #category : 'parsing' }
RwUrl >> privateInitializeFromText: aString relativeTo: aUrl [
	"initialize from the given string, as a relative URL.  aString will have had the scheme name removed, if it was present to begin with.  If it was, then the scheme name was the same as the receiver's scheme name"

	"by default, just do regular initialization"
	^self privateInitializeFromText: aString

]

{ #category : 'classification' }
RwUrl >> scheme [
	"return a string with the scheme of this URL.  For instance, HTTP"

	^self subclassResponsibility: #scheme

]

{ #category : 'private' }
RwUrl >> unescapePathSegment: aString [
	"Answer the path segment aString with each %XX escape decoded. A run of
	escapes is decoded as UTF-8, so %C3%A9 is one character. An escape that is
	not part of a well-formed UTF-8 sequence is kept as it is, as is a % not
	followed by two hex digits. So a%FFb and a%25FFb both decode to a%FFb, by
	design. Unlike #unescapePercents, which decodes form data, a + is left as it
	is: in a path it is a literal character."

	| ans pos runStart |
	ans := WriteStream on: String new.
	pos := 1.
	[ pos <= aString size ]
		whileTrue: [ 
			runStart := pos.
			[ self isPercentEscapeIn: aString at: pos ] whileTrue: [ pos := pos + 3 ].
			pos > runStart
				ifTrue: [ self nextPutPercentEscapes: (aString copyFrom: runStart to: pos - 1) on: ans ]
				ifFalse: [ 
					ans nextPut: (aString at: pos).
					pos := pos + 1 ] ].
	^ ans contents
]

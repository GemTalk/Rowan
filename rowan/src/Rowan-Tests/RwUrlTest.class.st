Class {
	#name : 'RwUrlTest',
	#superclass : 'RwAbstractTest',
	#category : 'Rowan-Tests'
}

{ #category : 'as yet unclassified' }
RwUrlTest class >> testParseNoErrors [
  "list of all of the url strings that should at least parse ... other tests should go into specific details of accessing fields"

  {'github://GsDevKit/GsDevKit:master/repository'.
  'gitfiletree://gitlab.com/GsDevKit/GsDevKit:350/repository'.
  'file:$GS_HOME/shared/repos/rowan/sample/'.
  'cypress:$GS_HOME/shared/repos/rowan/sample/'.
  'filetree://$GS_HOME/shared/repos/rowan/sample/'.
  'tonel://$GS_HOME/shared/repos/rowan/sample/'.
  'https://raw.githubusercontent.com/dalehenrich/sample/master/specs/Sample.ston'.
  'cypress:$GS_HOME/shared/repos/rowan/sample/repository/'.
  'smalltalk://github.com/dalehenrich/CypressReferenceImplementation:rowan/tonel'.
  'smalltalk://github.com/dalehenrich/CypressReferenceImplementation:rowan/tonel/'.
  'smalltalk://github.com/dalehenrich/CypressReferenceImplementation:rowan/'.
  'smalltalk://github.com/dalehenrich/CypressReferenceImplementation/'.
  'http://chaos.resnet.gatech.edu:8000/docs/java/index.html?A%20query%20#part'.
  'msw://chaos.resnet.gatech.edu:9000/testbook?top'.
  'telnet:chaos.resnet.gatech.edu'}
    do: [ :urlString | RwUrl fromString: urlString ]
]

{ #category : 'private' }
RwUrlTest >> sampleFileUrlStrings [
	"file: url, pathString pairs"

	"the complicated bit is the env variable in the url"

	^ {
		{ 'file:/home/dhenrich/_home/shared/repos/rowan/sample/' . '/home/dhenrich/_home/shared/repos/rowan/sample/' }.
		{ 'file:/home/dhenrich/_home/shared/repos/rowan/sample/spec.ston' . '/home/dhenrich/_home/shared/repos/rowan/sample/spec.ston' }.
		{ 'file:$GEMSTONE/shared/repos/rowan/sample/spec.ston' . '$GEMSTONE/shared/repos/rowan/sample/spec.ston' }.
	}
]

{ #category : 'private' }
RwUrlTest >> sampleUrlStrings [
  ^ {'github://GsDevKit/GsDevKit:master/repository'.
  'gitfiletree://gitlab.com/GsDevKit/GsDevKit:350/repository'.
  'file:$GS_HOME/shared/repos/rowan/sample/'.
  'cypress:$GS_HOME/shared/repos/rowan/sample/'.
  'filetree://$GS_HOME/shared/repos/rowan/sample/'.
  'tonel://$GS_HOME/shared/repos/rowan/sample/'.
  'https://raw.githubusercontent.com/dalehenrich/sample/master/specs/Sample.ston'.
  'cypress:$GS_HOME/shared/repos/rowan/sample/repository/'.
  'metacello://github.com/dalehenrich/CypressReferenceImplementation:rowan/tonel'.
  'metacello://github.com/dalehenrich/CypressReferenceImplementation:rowan/tonel/'.
  'metacello://github.com/dalehenrich/CypressReferenceImplementation:rowan/'.
  'metacello://github.com/dalehenrich/CypressReferenceImplementation/'.
  'http://chaos.resnet.gatech.edu:8000/docs/java/index.html?A%20query%20#part'.
  'msw://chaos.resnet.gatech.edu:9000/testbook?top'.
  'telnet:chaos.resnet.gatech.edu'}
]

{ #category : 'tests' }
RwUrlTest >> testAsRwRepository [

	| repos repoRoot testRepoPath loadedProject |
	loadedProject := Rowan image _projectForNonTestProject: 'Rowan'.
	repoRoot :=  loadedProject repositoryRootPath.
	testRepoPath := self _testRowanProjectsSandbox pathString.
	repos := {('cypress:' , testRepoPath , '/cypress/').
	('filetree://' , testRepoPath , '/filetree/').
	('tonel:' , testRepoPath , '/tonel/')}
		collect: [ :urlString | urlString -> urlString asRwRepository ].
	repos
		do: [ :assoc | 
			| repo x y |
			repo := assoc value.
			self assert: (x := repo url) = (y := assoc key) ]
]

{ #category : 'tests' }
RwUrlTest >> testAsRwUrl [
  self sampleUrlStrings
    do: [ :urlString | 
      | url |
      RwUrl fromString: urlString.
      url := urlString asRwUrl.
      self assert: url printString = urlString ]
]

{ #category : 'tests' }
RwUrlTest >> testAsRwUrlForFileUrls [

	self sampleFileUrlStrings
		do: [ :ar | 
			| url urlString fileString pathString dirString x |
			urlString := ar at: 1.
			fileString := ar at: 2.
			RwUrl fromString: urlString.
			url := urlString asRwUrl.
			pathString := url pathString.
			dirString := url pathDirString.
			self assert: (pathString = fileString).
			self assert: url printString = urlString.
			pathString last = $/
				ifTrue: [  self assert: dirString = pathString ]
				ifFalse: [ 
					"use asFileReference to expand env vars in path"
					self assert: (dirString asFileReference pathString) = (x :=  pathString asFileReference parent pathString) ] ]
]

{ #category : 'tests' }
RwUrlTest >> testFileUrlPathDecodesPercentEscapes [

	| url |
	url := 'file:/home/user/products/a%20b/c%2Bd/spec.ston' asRwUrl.
	self assert: url pathString equals: '/home/user/products/a b/c+d/spec.ston'
]

{ #category : 'tests' }
RwUrlTest >> testFileUrlPathKeepsMalformedEscapes [

	| url |
	url := 'file:/a%zz/b%/c%4/d%2b/e%4z/f%z4' asRwUrl.
	self
		assert: url segments asArray
		equals: { 'a%zz' . 'b%' . 'c%4' . 'd+' . 'e%4z' . 'f%z4' }
]

{ #category : 'tests' }
RwUrlTest >> testFileUrlPathKeepsPlus [

	| urlString url |
	urlString := 'file:/home/user/products/GemStone64Bit4.0.0.a4-arm64.Darwin+rowan-794c61f16/projects/superDoit/rowan/components/SuperDoit.ston'.
	url := urlString asRwUrl.
	self
		assert: url pathString
		equals: '/home/user/products/GemStone64Bit4.0.0.a4-arm64.Darwin+rowan-794c61f16/projects/superDoit/rowan/components/SuperDoit.ston'.
	self assert: url printString equals: urlString
]

{ #category : 'tests' }
RwUrlTest >> testFileUrlRelativePathKeepsPlus [

	| url |
	url := RwFileUrl new
		privateInitializeFromText: 'a+b/c%20d/spec.ston'
		relativeTo: 'file:/home/user/products/' asRwUrl.
	self assert: url pathString equals: '/home/user/products/a+b/c d/spec.ston'
]

{ #category : 'tests' }
RwUrlTest >> testHttpUrlDecodesEscapedUserinfo [

	| url |
	url := 'https://us%40er:p%3Aw@example.com/x' asRwUrl.
	self assert: url username equals: 'us@er'.
	self assert: url password equals: 'p:w'
]

{ #category : 'tests' }
RwUrlTest >> testHttpUrlPathKeepsPlus [

	| urlString url |
	urlString := 'https://example.com/products/a+b/c%20d/e%2Bf/spec.ston'.
	url := urlString asRwUrl.
	self
		assert: url segments asArray
		equals: { 'products' . 'a+b' . 'c d' . 'e+f' . 'spec.ston' }.
	urlString := 'http://example.com/products/Darwin+rowan/spec.ston'.
	self assert: urlString asRwUrl printString equals: urlString
]

{ #category : 'tests' }
RwUrlTest >> testHttpUrlUserinfoKeepsMalformedEscapes [

	| url |
	url := 'https://us%zzer:pw%@example.com/x' asRwUrl.
	self assert: url username equals: 'us%zzer'.
	self assert: url password equals: 'pw%'
]

{ #category : 'tests' }
RwUrlTest >> testHttpUrlUserinfoKeepsPlus [

	| url |
	url := 'https://us+er:p+w%2Bx@example.com/x' asRwUrl.
	self assert: url username equals: 'us+er'.
	self assert: url password equals: 'p+w+x'
]

{ #category : 'tests' }
RwUrlTest >> testUnescapePercentsDecodesFormData [

	self assert: 'a%20b+c%2Bd%2b' unescapePercents equals: 'a b c+d+'
]

{ #category : 'tests' }
RwUrlTest >> testUrlPathDecodesUtf8Escapes [

	| eAcute euro |
	eAcute := String with: (Character withValue: 16rE9).
	euro := String with: (Character withValue: 16r20AC).
	self
		assert: 'file:/a/caf%C3%A9/%e2%82%ac' asRwUrl segments asArray
		equals: { 'a' . 'caf' , eAcute . euro }.
	self
		assert: 'https://example.com/caf%C3%A9/x' asRwUrl segments asArray
		equals: { 'caf' , eAcute . 'x' }.
	self
		assert: ('file:/' , eAcute , '%C3%A9') asRwUrl segments asArray
		equals: { eAcute , eAcute }.
	self
		assert: 'file:/a%F0%9F%98%80b' asRwUrl segments asArray
		equals: { 'a' , (String with: (Character withValue: 16r1F600)) , 'b' }
]

{ #category : 'tests' }
RwUrlTest >> testUrlPathKeepsInvalidUtf8Escapes [

	self
		assert: 'file:/a%FFb/c%C3/%C3%28/d%20%FF' asRwUrl segments asArray
		equals: { 'a%FFb' . 'c%C3' . '%C3(' . 'd %FF' }.
	"a lone continuation byte"
	self assert: 'file:/x%A9' asRwUrl segments asArray equals: { 'x%A9' }.
	"overlong encodings of /"
	self
		assert: 'file:/%C0%AF/%E0%80%AF/%F0%80%80%AF' asRwUrl segments asArray
		equals: { '%C0%AF' . '%E0%80%AF' . '%F0%80%80%AF' }.
	"an encoded surrogate, and a code point above U+10FFFF"
	self
		assert: 'file:/%ED%A0%80/%F4%90%80%80' asRwUrl segments asArray
		equals: { '%ED%A0%80' . '%F4%90%80%80' }.
	"lead bytes that never start a sequence, followed by three continuation bytes"
	self
		assert: 'file:/%F5%80%80%80/%F8%80%80%80/%FF%80%80%80' asRwUrl segments asArray
		equals: { '%F5%80%80%80' . '%F8%80%80%80' . '%FF%80%80%80' }.
	"an invalid third or fourth byte"
	self
		assert: 'file:/%E2%82%41/%F0%9F%98%41' asRwUrl segments asArray
		equals: { '%E2%82A' . '%F0%9F%98A' }.
	self
		assert: 'https://example.com/a%FFb/x' asRwUrl segments asArray
		equals: { 'a%FFb' . 'x' }
]

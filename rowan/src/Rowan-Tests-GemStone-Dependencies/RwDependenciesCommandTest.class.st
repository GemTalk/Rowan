"
Tests for the rowan command (bin/rowan), run with /bin/sh through GsHostProcess, against the git fixtures of RwPrjDependenciesToolTest. Each command runs with ROWAN_PROJECTS_HOME set to the sandbox, so the dependency cache is in the sandbox, and removed with it.

All but rowan load run solo, with superdoit_rowan3_solo, against the solo extent of the GemStone it finds ($GEMSTONE/bin/extent0.rowan3.dbf). A test that needs it does nothing (logging why) when superdoit_rowan3_solo is not on the PATH, or when the Rowan of that extent has no project dependencies.
"
Class {
	#name : 'RwDependenciesCommandTest',
	#superclass : 'RwPrjDependenciesToolTest',
	#category : 'Rowan-Tests-GemStone-Dependencies'
}

{ #category : 'private' }
RwDependenciesCommandTest >> commandUnavailableReason [
	"Why the solo rowan commands cannot run here, or nil when they can"

	(self shell: 'command -v superdoit_rowan3_solo' in: sandbox) first = 0
		ifFalse: [ ^ 'superdoit_rowan3_solo is not on the PATH' ].
	((self rowan: 'resolve --project=' , (self quoted: (sandbox / 'no-project') pathString) in: sandbox) last
		includesString: 'has no project dependencies')
		ifTrue: [ ^ 'the Rowan in the solo extent of superdoit_rowan3_solo ($GEMSTONE/bin/extent0.rowan3.dbf) has no project dependencies' ].
	^ nil

]

{ #category : 'private' }
RwDependenciesCommandTest >> quoted: aString [
	"aString quoted for /bin/sh"

	^ '''' , (aString copyReplaceAll: '''' with: '''\''''') , ''''

]

{ #category : 'private' }
RwDependenciesCommandTest >> rowan: argumentsString in: aDirectory [
	"Run bin/rowan of the Rowan project with argumentsString, in aDirectory, and answer { exit status. stdout. stderr }"

	^ self
		shell: (self quoted: ((Rowan projectNamed: 'Rowan') repositoryRoot / 'bin' / 'rowan') pathString) , ' ' , argumentsString
		in: aDirectory

]

{ #category : 'private' }
RwDependenciesCommandTest >> shell: aCommandString in: aDirectory [
	"Run aCommandString with /bin/sh in aDirectory, with ROWAN_PROJECTS_HOME the sandbox's home directory, and answer { exit status. stdout. stderr }"

	| home out err status |
	home := sandbox / 'home'.
	home ensureCreateDirectory.
	out := sandbox / 'command.out'.
	err := sandbox / 'command.err'.
	status := sandbox / 'command.status'.
	GsHostProcess
		execute: '/bin/sh'
		args:
			{'-c'.
			('cd ' , (self quoted: aDirectory pathString) , ' && ROWAN_PROJECTS_HOME=' , (self quoted: home pathString) , ' '
				, aCommandString , ' >' , (self quoted: out pathString) , ' 2>' , (self quoted: err pathString) , '; echo $? >'
				, (self quoted: status pathString))}.
	^ {(status contents trimBoth asInteger).
	(out contents).
	(err contents)}

]

{ #category : 'private' }
RwDependenciesCommandTest >> skipBecause: aString [
	"Rowan's tests return early when what they test is unavailable; log why"

	GsFile gciLogServer: 'SKIPPED ' , self class name , '>>' , testSelector , ': ' , aString

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testAddThenResolve [
	"rowan add writes project.ston and the lock file, and prints what it pinned; rowan resolve, in the project's directory, writes the same lock file again"

	| result lockContents |
	self commandUnavailableReason ifNotNil: [ :reason | ^ self skipBecause: reason ].
	self writeAppDependencies: nil uses: #() projectNames: #().
	result := self
		rowan:
			'add ' , (self quoted: (self remote: 'lib')) , ' --from=1.0.0 --project='
				, (self quoted: self appDirectory pathString)
		in: sandbox.
	self assert: result first = 0 description: result last.
	self assert: (result at: 2) equals: 'base (none) -> 1.0.0
lib (none) -> 1.2.0
'.
	self
		assert: (RwSpecification fromFile: self projectFile pathString) dependencies asArray
		equals:
			{(RwProjectDependency
				fromSpec:
					(Dictionary new
						at: #url put: (self remote: 'lib');
						at: #from put: '1.0.0';
						yourself))}.
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'lib') version equals: '1.2.0'.
	lockContents := self lockFile contents.
	self lockFile ensureDelete.
	result := self rowan: 'resolve' in: self appDirectory.
	self assert: result first = 0 description: result last.
	self assert: (result at: 2) equals: 'base (none) -> 1.0.0
lib (none) -> 1.2.0
'.
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testCamelCaseOptionsWithEquals [
	"The option names superDoit declares, with =, as Rowan's other scripts take them"

	| mcp result |
	self commandUnavailableReason ifNotNil: [ :reason | ^ self skipBecause: reason ].
	self writeAppDependencies: nil uses: #() projectNames: #().
	mcp := (sandbox / 'work' / 'mcp_server') pathString.
	result := self
		rowan: 'add --localPath=' , (self quoted: mcp) , ' --project=' , (self quoted: self appDirectory pathString)
		in: sandbox.
	self assert: result first = 0 description: result last.
	self
		assert: (RwSpecification fromFile: self projectFile pathString) dependencies asArray
		equals:
			{(RwProjectDependency
				fromSpec:
					(Dictionary new
						at: #localPath put: mcp;
						yourself))}

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testConflictExitsNonZeroWithExplanation [
	"lib needs base #exact 1.0.0, so adding base #from 2.0.0 conflicts: the exit status is not 0, the explanation names both on stderr, and project.ston and the lock file are left as they were"

	| work projectContents lockContents result |
	self commandUnavailableReason ifNotNil: [ :reason | ^ self skipBecause: reason ].
	work := sandbox / 'work' / 'base'.
	self writePackage: 'DepTestBase-Core' className: 'DepTestBase' version: '2.0.0' in: work.
	self commitAndTag: '2.0.0' in: work.
	self git: 'fetch -q ''' , work pathString , ''' ''+refs/tags/*:refs/tags/*''' in: sandbox / 'remotes' / 'base.git'.
	self appDependencyOnLibFrom100.
	self writeLock.
	projectContents := self projectFile contents.
	lockContents := self lockFile contents.
	result := self
		rowan:
			'add ' , (self quoted: (self remote: 'base')) , ' --from=2.0.0 --project='
				, (self quoted: self appDirectory pathString)
		in: sandbox.
	self deny: result first = 0.
	self assert: ((result at: 3) includesString: 'base') description: result last.
	self assert: ((result at: 3) includesString: 'lib') description: result last.
	self assert: (result at: 2) equals: ''.
	self assert: self projectFile contents equals: projectContents.
	self assert: self lockFile contents equals: lockContents

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testHelp [
	"rowan --help names each command, and exits 0"

	| result |
	result := self rowan: '--help' in: sandbox.
	self assert: result first = 0 description: result last.
	#('rowan add' 'rowan resolve' 'rowan update' 'rowan outdated' 'rowan load' '--project=')
		do: [ :each | self assert: ((result at: 2) includesString: each) description: each ]

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testLoadIsGivenTheShellsDirectory [
	"rowan load runs in a gem, whose working directory is not the shell's: without --project before --, it is given the shell's directory. A copy of bin/rowan beside a rowanLoad.stone that prints its arguments shows what it is given, with no stone."

	| bin result |
	bin := sandbox / 'bin'.
	bin ensureCreateDirectory.
	self
		shell:
			'cp ' , (self quoted: ((Rowan projectNamed: 'Rowan') repositoryRoot / 'bin' / 'rowan') pathString) , ' '
				, (self quoted: (bin / 'rowan') pathString)
		in: sandbox.
	self
		write:
			'#!/bin/sh
for each in "$@"; do echo "$each"; done
'
		to: bin / 'rowanLoad.stone'.
	self shell: 'chmod +x ' , (self quoted: (bin / 'rowanLoad.stone') pathString) in: sandbox.
	result := self shell: (self quoted: (bin / 'rowan') pathString) , ' load -- -L -I .topazini' in: sandbox / 'work'.
	self assert: result first = 0 description: result last.
	self
		assert: (result at: 2)
		equals: '--project=' , (sandbox / 'work') pathString , '
--
-L
-I
.topazini
'.
	result := self shell: (self quoted: (bin / 'rowan') pathString) , ' load --project /elsewhere -- -L' in: sandbox / 'work'.
	self assert: (result at: 2) equals: '--project=/elsewhere
--
-L
'.
	result := self shell: (self quoted: (bin / 'rowan') pathString) , ' load -- --project=/topaz' in: sandbox / 'work'.
	self assert: (result at: 2) equals: '--project=' , (sandbox / 'work') pathString , '
--
--project=/topaz
'

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testOptionWithoutValueIsAnError [
	"An option that takes a value, given none, exits non-zero naming it on stderr, and prints nothing on stdout"

	| result |
	result := self rowan: 'add ' , (self quoted: (self remote: 'lib')) , ' --from' in: sandbox.
	self deny: result first = 0.
	self assert: ((result at: 3) includesString: '--from') description: result last.
	self assert: (result at: 2) equals: ''

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testOutdatedPrintsTable [
	"lib is locked at 1.0.0: its requirement allows 1.2.0, and 2.0.0 is the newest"

	| result |
	self commandUnavailableReason ifNotNil: [ :reason | ^ self skipBecause: reason ].
	self appDependencyOnLibFrom100.
	self writeLock.
	result := self rowan: 'outdated --project=' , (self quoted: self appDirectory pathString) in: sandbox.
	self assert: result first = 0 description: result last.
	self assert: (result at: 2) equals: 'Dependency  Locked  Allowed  Newest
lib         1.0.0   1.2.0    2.0.0
'

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testSpecOptionSpellings [
	"The spellings of the design: a value after a space, and kebab-case names (--local-path)"

	| mcp result |
	self commandUnavailableReason ifNotNil: [ :reason | ^ self skipBecause: reason ].
	self writeAppDependencies: nil uses: #() projectNames: #().
	mcp := (sandbox / 'work' / 'mcp_server') pathString.
	result := self
		rowan: 'add ' , (self quoted: (self remote: 'lib')) , ' --from 1.0.0 --project ' , (self quoted: self appDirectory pathString)
		in: sandbox.
	self assert: result first = 0 description: result last.
	result := self rowan: 'add --local-path ' , (self quoted: mcp) in: self appDirectory.
	self assert: result first = 0 description: result last.
	self
		assert: (RwSpecification fromFile: self projectFile pathString) dependencies asArray
		equals:
			{(RwProjectDependency
				fromSpec:
					(Dictionary new
						at: #url put: (self remote: 'lib');
						at: #from put: '1.0.0';
						yourself)).
			(RwProjectDependency
				fromSpec:
					(Dictionary new
						at: #localPath put: mcp;
						yourself))}.
	self assert: ((RwResolvedDependencies readFrom: self lockFile) pinFor: 'lib') version equals: '1.2.0'

]

{ #category : 'tests' }
RwDependenciesCommandTest >> testUnknownCommandIsAnError [
	"An unknown command exits non-zero, naming it on stderr"

	| result |
	result := self rowan: 'frobnicate' in: sandbox.
	self deny: result first = 0.
	self assert: ((result at: 3) includesString: 'frobnicate') description: result last.
	self assert: (result at: 2) equals: ''

]

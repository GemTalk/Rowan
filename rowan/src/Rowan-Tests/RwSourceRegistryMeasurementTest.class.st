"
What the source registry's bookkeeping costs, reported in the test output rather than asserted, at three sizes:

	Brain Freeze  -- the Brain Freeze demo's own code (19 modules, about 6.7 KB each), November 2026
	10x Brain Freeze
	dependencies  -- the size of Brain Freeze's virtualenv (about 2,500 modules, 12.8 KB each): what deploying third-party packages will look like

The modules are generated in RwToySourceFormat with each size's average shape, so the numbers are Rowan's alone; the parse is the toy format's and is reported only for scale. The test asserts what the measurements rely on: nothing changes when nothing was edited, and one edit is one change.

The dependencies size holds about 30 MB of source in temporary object memory; a gem needs GEM_TEMPOBJ_CACHE_SIZE well above that.
"
Class {
	#name : 'RwSourceRegistryMeasurementTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwSourceRegistryMeasurementTest >> _measure: label modules: moduleCount statements: statementCount functions: functionCount classes: classCount methodsPerClass: methodCount bodyLines: bodyLineCount [
	| texts modules registry bytes parseUs recordUs unchangedUs editUs dirtyUs listUs edited changes dirty |
	texts := (1 to: moduleCount)
		collect: [ :index |
			self
				_moduleText: index
				statements: statementCount
				functions: functionCount
				classes: classCount
				methodsPerClass: methodCount
				bodyLines: bodyLineCount ].
	bytes := texts inject: 0 into: [ :sum :text | sum + text size ].
	parseUs := System
		microsecondsToRun: [
			modules := (1 to: moduleCount)
				collect: [ :index | RwToySourceFormat moduleNamed: 'module_' , index printString from: (texts at: index) ] ].
	registry := RwSourceRegistry new.

	recordUs := System microsecondsToRun: [ modules do: [ :module | registry recordLoad: module ] ].
	unchangedUs := System
		microsecondsToRun: [ modules do: [ :module | self assert: (registry changesToLoad: module) isEmpty ] ].
	edited := RwToySourceFormat
		moduleNamed: 'module_1'
		from: (self _oneEditOf: texts first).
	editUs := System microsecondsToRun: [ changes := registry changesToLoad: edited ].
	dirtyUs := System microsecondsToRun: [ registry markDirty: 'module_1' ].
	listUs := System microsecondsToRun: [ dirty := registry dirtyModules ].

	self assert: changes size equals: 1.
	self assert: dirty size equals: 1.
	GsFile
		gciLogServer:
			'RwSourceRegistry cost, ' , label , ': ' , moduleCount printString , ' modules, '
				, (bytes // 1024) printString , ' KB of source. record every load '
				, (self _ms: recordUs) , ' ('
				, (self _tenths: recordUs * 10 // moduleCount) , ' us a module); diff every module, unchanged '
				, (self _ms: unchangedUs) , '; diff one module after one edit '
				, (self _ms: editUs) , '; mark one dirty ' , (self _ms: dirtyUs)
				, '; list dirty ' , (self _ms: listUs) , '. (toy parse, for scale: '
				, (self _ms: parseUs) , ')'
]

{ #category : 'private' }
RwSourceRegistryMeasurementTest >> _moduleText: index statements: statementCount functions: functionCount classes: classCount methodsPerClass: methodCount bodyLines: bodyLineCount [
	| stream body |
	stream := WriteStream on: String new.
	body := [ :indent |
	1 to: bodyLineCount do: [ :line |
		stream
			nextPutAll: indent;
			nextPutAll: 'value = value + ' , line printString , '  # about as long as a real line';
			nextPut: Character lf ] ].
	1 to: statementCount do: [ :n |
		stream
			nextPutAll: 'SETTING_' , n printString , ' = configure(' , index printString , ', ''padding to a real length'')';
			nextPut: Character lf ].
	1 to: functionCount do: [ :n |
		stream
			nextPut: Character lf;
			nextPutAll: 'def function_' , n printString , '(value)';
			nextPut: Character lf.
		body value: '  ' ].
	1 to: classCount do: [ :n |
		stream
			nextPut: Character lf;
			nextPutAll: 'class Class_' , n printString;
			nextPut: Character lf;
			nextPutAll: '  kind = ''generated''';
			nextPut: Character lf.
		1 to: methodCount do: [ :m |
			stream
				nextPutAll: '  def method_' , m printString , '(self, value)';
				nextPut: Character lf.
			body value: '    ' ] ].
	^ stream contents
]

{ #category : 'private' }
RwSourceRegistryMeasurementTest >> _ms: microseconds [
	^ (self _tenths: microseconds // 100) , ' ms'
]

{ #category : 'private' }
RwSourceRegistryMeasurementTest >> _oneEditOf: aString [
	| old index |
	old := 'value = value + 1 '.
	index := aString indexOfSubCollection: old.
	^ (aString copyFrom: 1 to: index - 1) , 'value = value + 100 '
		, (aString copyFrom: index + old size to: aString size)
]

{ #category : 'private' }
RwSourceRegistryMeasurementTest >> _tenths: anInteger [
	"anInteger tenths, printed with one decimal place"

	^ (anInteger // 10) printString , '.' , (anInteger \\ 10) printString
]

{ #category : 'tests' }
RwSourceRegistryMeasurementTest >> testReportTheCostOfBookkeeping [
	self
		_measure: 'Brain Freeze'
		modules: 19
		statements: 10
		functions: 6
		classes: 1
		methodsPerClass: 3
		bodyLines: 13.
	self
		_measure: '10x Brain Freeze'
		modules: 190
		statements: 10
		functions: 6
		classes: 1
		methodsPerClass: 3
		bodyLines: 13.
	self
		_measure: 'dependencies'
		modules: 2500
		statements: 9
		functions: 3
		classes: 3
		methodsPerClass: 4
		bodyLines: 15
]

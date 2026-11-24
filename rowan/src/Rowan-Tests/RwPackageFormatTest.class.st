"
Rowan knows its own package formats, and any format another project registers.
"
Class {
	#name : 'RwPackageFormatTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests'
}

{ #category : 'private' }
RwPackageFormatTest >> _provideTestFormatDuring: aBlock [
	"Register the test format, as a project would on load, run aBlock, then unregister it"

	RwPackageFormat register: RwPackageFormatTestFormat.
	^ aBlock ensure: [ RwPackageFormat unregister: RwPackageFormatTestFormat ]
]

{ #category : 'tests' }
RwPackageFormatTest >> testAFormatIsKnownOnlyWhileRegistered [
	self
		_provideTestFormatDuring: [
			self
				assert: (RwPackageFormat named: 'rowan-test') == RwPackageFormatTestFormat.
			self assert: (RwPackageFormat formatNames includes: 'rowan-test') ].

	self deny: (RwPackageFormat formatNames includes: 'rowan-test').
	self should: [ RwPackageFormat named: 'rowan-test' ] raise: Error
]

{ #category : 'tests' }
RwPackageFormatTest >> testAnUnknownFormatIsRefusedNamingTheKnownOnes [
	| message |
	message := [
	RwPackageFormat named: 'no-such-format'.
	nil ]
		on: Error
		do: [ :ex | ex return: ex messageText ].

	self assert: message notNil.
	self assert: (message includesString: 'no-such-format').
	self assert: (message includesString: 'filetree').
	self assert: (message includesString: 'tonel').
	self assert: (message includesString: 'topaz')
]

{ #category : 'tests' }
RwPackageFormatTest >> testASpecificationAcceptsAnyLoadedFormat [
	| spec |
	spec := RwProjectSpecificationV2 new.

	self
		_provideTestFormatDuring: [
			spec packageFormat: 'rowan-test'.
			self assert: spec packageFormat equals: 'rowan-test' ].

	self should: [ spec packageFormat: 'rowan-test' ] raise: Error.
	self assert: spec packageFormat equals: 'rowan-test'
]

{ #category : 'tests' }
RwPackageFormatTest >> testOnlyTonelRewritesASingleClassFile [
	self
		assert: (RwPackageFormat named: 'tonel') classFileWriterVisitorClass
		equals: RwModificationTonelWriterVisitorV2.
	self assert: (RwPackageFormat named: 'filetree') classFileWriterVisitorClass isNil.
	self assert: (RwPackageFormat named: 'topaz') classFileWriterVisitorClass isNil
]

{ #category : 'tests' }
RwPackageFormatTest >> testRowansOwnFormatsReadAndWriteWithTheirVisitors [
	"other projects may add formats of their own, so these are included rather than the whole list"
	#('filetree' 'tonel' 'topaz')
		do: [ :name | self assert: (RwPackageFormat formatNames includes: name) ].
	self
		assert: (RwPackageFormat named: 'tonel') readerVisitorClass
		equals: RwRepositoryResolvedProjectStrictTonelReaderVisitorV2.
	self
		assert: (RwPackageFormat named: 'tonel') writerVisitorClass
		equals: RwModificationTonelWriterVisitorV2.
	self
		assert: (RwPackageFormat named: 'filetree') readerVisitorClass
		equals: RwRepositoryResolvedProjectFiletreeReaderVisitorV2.
	self
		assert: (RwPackageFormat named: 'filetree') writerVisitorClass
		equals: RwModificationFiletreeWriterVisitorV2.
	self
		assert: (RwPackageFormat named: 'topaz') readerVisitorClass
		equals: RwRepositoryResolvedProjectTopazPackageReaderVisitorV2.
	self
		assert: (RwPackageFormat named: 'topaz') writerVisitorClass
		equals: RwGsModificationTopazPackageWriterVisitorV2
]

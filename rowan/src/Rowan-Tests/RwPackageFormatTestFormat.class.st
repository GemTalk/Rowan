"
A package format that RwPackageFormatTest registers for the length of a test, as another project would.
"
Class {
	#name : 'RwPackageFormatTestFormat',
	#superclass : 'RwPackageFormat',
	#category : 'Rowan-Tests'
}

{ #category : 'accessing' }
RwPackageFormatTestFormat class >> formatName [
	^ 'rowan-test'
]

{ #category : 'visitors' }
RwPackageFormatTestFormat class >> readerVisitorClass [
	^ RwRepositoryResolvedProjectFiletreeReaderVisitorV2
]

{ #category : 'visitors' }
RwPackageFormatTestFormat class >> writerVisitorClass [
	^ RwModificationFiletreeWriterVisitorV2
]

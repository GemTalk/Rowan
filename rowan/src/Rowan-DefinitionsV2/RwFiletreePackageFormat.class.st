"
FileTree: one directory per class, one file per method.
"
Class {
	#name : 'RwFiletreePackageFormat',
	#superclass : 'RwPackageFormat',
	#category : 'Rowan-DefinitionsV2'
}

{ #category : 'accessing' }
RwFiletreePackageFormat class >> formatName [
	^ 'filetree'
]

{ #category : 'visitors' }
RwFiletreePackageFormat class >> readerVisitorClass [
	^ RwRepositoryResolvedProjectFiletreeReaderVisitorV2
]

{ #category : 'visitors' }
RwFiletreePackageFormat class >> writerVisitorClass [
	^ RwModificationFiletreeWriterVisitorV2
]

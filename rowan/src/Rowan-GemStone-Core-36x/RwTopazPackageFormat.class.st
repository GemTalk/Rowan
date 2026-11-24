"
Topaz: a package as a topaz file-in script.
"
Class {
	#name : 'RwTopazPackageFormat',
	#superclass : 'RwPackageFormat',
	#category : 'Rowan-GemStone-Core-36x'
}

{ #category : 'accessing' }
RwTopazPackageFormat class >> formatName [
	^ 'topaz'
]

{ #category : 'visitors' }
RwTopazPackageFormat class >> readerVisitorClass [
	^ RwRepositoryResolvedProjectTopazPackageReaderVisitorV2
]

{ #category : 'visitors' }
RwTopazPackageFormat class >> writerVisitorClass [
	^ RwGsModificationTopazPackageWriterVisitorV2
]

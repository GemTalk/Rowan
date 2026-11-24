"
Tonel: one file per class, holding the class definition and its methods. Rowan's default format.
"
Class {
	#name : 'RwTonelPackageFormat',
	#superclass : 'RwPackageFormat',
	#category : 'Rowan-DefinitionsV2'
}

{ #category : 'visitors' }
RwTonelPackageFormat class >> classFileWriterVisitorClass [
	^ RwModificationTonelWriterVisitorV2
]

{ #category : 'accessing' }
RwTonelPackageFormat class >> formatName [
	^ 'tonel'
]

{ #category : 'visitors' }
RwTonelPackageFormat class >> readerVisitorClass [
	^ RwRepositoryResolvedProjectStrictTonelReaderVisitorV2
]

{ #category : 'visitors' }
RwTonelPackageFormat class >> writerVisitorClass [
	^ RwModificationTonelWriterVisitorV2
]

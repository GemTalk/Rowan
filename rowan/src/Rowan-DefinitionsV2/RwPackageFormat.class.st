"
I am a package format: how a project's packages are laid out on disk, and the classes that read and write them.

Each format is a subclass of me that answers its name and its visitor classes. Rowan's own formats (tonel, filetree and topaz) are always known. A format from another project is known once it is registered:

	RwPackageFormat register: MyPackageFormat

and forgotten when it is unregistered. The registry is persistent, so whoever registers commits, and a project that registers a format on load unregisters it on unload. A registered format replaces one of Rowan's own with the same name.
"
Class {
	#name : 'RwPackageFormat',
	#superclass : 'Object',
	#classVars : [
		'RegisteredFormats'
	],
	#category : 'Rowan-DefinitionsV2'
}

{ #category : 'private' }
RwPackageFormat class >> _builtInFormats [
	^ {RwFiletreePackageFormat.
	RwTonelPackageFormat.
	RwTopazPackageFormat}
]

{ #category : 'private' }
RwPackageFormat class >> _formatNamesDescription [
	| stream |
	stream := WriteStream on: String new.
	self formatNames
		do: [ :aName | stream nextPutAll: aName ]
		separatedBy: [ stream nextPutAll: ', ' ].
	^ stream contents
]

{ #category : 'private' }
RwPackageFormat class >> _formatsByName [
	| formats |
	formats := Dictionary new.
	self _builtInFormats
		do: [ :aFormat | formats at: aFormat formatName put: aFormat ].
	RegisteredFormats
		ifNotNil: [ :registered |
			registered
				keysAndValuesDo: [ :aName :aFormat | formats at: aName put: aFormat ] ].
	^ formats
]

{ #category : 'visitors' }
RwPackageFormat class >> classFileWriterVisitorClass [
	"The visitor that writes a single class file in canonical form, or nil when the format has no such thing"

	^ nil
]

{ #category : 'accessing' }
RwPackageFormat class >> formatName [
	^ self subclassResponsibility: #'formatName'
]

{ #category : 'formats' }
RwPackageFormat class >> formatNames [
	"The names of the formats known, sorted"

	^ self _formatsByName keys asSortedCollection asArray
]

{ #category : 'formats' }
RwPackageFormat class >> formats [
	^ self _formatsByName values asArray
]

{ #category : 'formats' }
RwPackageFormat class >> named: aString [
	^ self
		named: aString
		ifAbsent: [
			self
				error:
					'Unknown package format ' , aString printString , '. Should be one of: '
						, self _formatNamesDescription ]
]

{ #category : 'formats' }
RwPackageFormat class >> named: aString ifAbsent: absentBlock [
	^ self _formatsByName at: aString ifAbsent: absentBlock
]

{ #category : 'visitors' }
RwPackageFormat class >> readerVisitorClass [
	"The visitor that reads a resolved project's packages from disk"

	^ self subclassResponsibility: #'readerVisitorClass'
]

{ #category : 'registry' }
RwPackageFormat class >> register: aFormatClass [
	"Make aFormatClass known under its name. The registry is persistent: commit to keep it."

	RegisteredFormats ifNil: [ RegisteredFormats := Dictionary new ].
	RegisteredFormats at: aFormatClass formatName put: aFormatClass
]

{ #category : 'registry' }
RwPackageFormat class >> unregister: aFormatClass [
	"Forget aFormatClass, if it is the format registered under its name. The registry is persistent: commit to keep it."

	RegisteredFormats ifNil: [ ^ self ].
	(RegisteredFormats at: aFormatClass formatName ifAbsent: [ nil ]) == aFormatClass
		ifTrue: [ RegisteredFormats removeKey: aFormatClass formatName ]
]

{ #category : 'visitors' }
RwPackageFormat class >> writerVisitorClass [
	"The visitor that writes a project modification's packages to disk"

	^ self subclassResponsibility: #'writerVisitorClass'
]

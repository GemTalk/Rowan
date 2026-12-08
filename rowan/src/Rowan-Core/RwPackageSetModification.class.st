"
A modification showing the difference between two PackageSets. The elements are packages. Key is package name.
movedClasses are classes that have moved from one package to another within the package set.
movedMethods are methods that have moved from a class definition to an extension of that class, or vice versa, or between two extensions of the same class.
"
Class {
	#name : 'RwPackageSetModification',
	#superclass : 'RwEntitySetModification',
	#category : 'Rowan-Core'
}

{ #category : 'visiting' }
RwPackageSetModification >> acceptVisitor: aVisitor [

	^aVisitor visitPackageSetModification: self
]

{ #category : 'enumerating' }
RwPackageSetModification >> classesModificationAndPackageModificationAndProjectModificationDo: aBlock [

	"enumerate the classesModification in the packagesModification in the projectModification in the receiver.
		The classesModification, packageModification are arguments to the block. "

	elementsModified
		do: [ :packageModification | aBlock cull: packageModification classesModification cull: packageModification  ]

]

{ #category : 'enumerating' }
RwPackageSetModification >> classesModificationAndPackageModificationDo: aBlock [

	"enumerate the classesModification in the packagesModification in the receiver.
		The classesModification and ppackageModification are arguments to the block. "

	elementsModified
		do: [ :packageModification | aBlock cull: packageModification classesModification cull: packageModification  ]

]

{ #category : 'private - moves' }
RwPackageSetModification >> findAddedClasses [

	| addedClasses |
	addedClasses := Dictionary new.
	elementsModified do: 
			[:packageModification |
			| classesModification |
			classesModification := packageModification classesModification.
			classesModification elementsModified do: 
					[:classModification |
					classModification before isEmpty
						ifTrue: 
							[| newClass |
							newClass := classModification after.
							addedClasses at: newClass key
								put: (RwClassAdditionOrRemoval
										packageDefinition: packageModification before
										classKey: newClass key
										classesModification: classesModification)]]].
	^addedClasses
]

{ #category : 'private - moves' }
RwPackageSetModification >> findRemovedClasses [

	| removedTraits |
	removedTraits := Dictionary new.
	elementsModified do: 
			[:packageModification |
			| traitsModification |
			traitsModification := packageModification traitsModification.
			traitsModification elementsModified do: 
					[:traitModification |
					traitModification after isEmpty
						ifTrue: 
							[| oldTrait |
							oldTrait := traitModification before.
							removedTraits at: oldTrait key
								put: (RwTraitAdditionOrRemoval
										packageDefinition: packageModification after
										traitKey: oldTrait key
										traitModification: traitModification)]]].
	^removedTraits
]

{ #category : 'initialization' }
RwPackageSetModification >> initialize [

	super initialize.
	movedClasses := Set new.
	movedMethods := Set new
]

{ #category : 'private - moves' }
RwPackageSetModification >> updateForClassMoveFrom: removal to: addition [
	"Transform the given removal and addition to a move."

	| oldDefinition newDefinition classModification |
	oldDefinition := (removal classesModification
				modificationOf: removal classKey) before.
	newDefinition := (addition classesModification
				modificationOf: addition classKey) after.

	"Delete the removal and the addition."
	removal classesModification removeModificationOf: removal classKey.
	addition classesModification removeModificationOf: addition classKey.

	"Record the move."
	movedClasses add: (RwClassMove
				classBefore: oldDefinition
				classAfter: newDefinition
				packageBefore: removal packageDefinition
				packageAfter: addition packageDefinition).

	"Does the class have other modifications that need to be recorded?"
	classModification := newDefinition compareAgainstBase: oldDefinition.
	classModification isEmpty
		ifFalse: 
			[addition classesModification addElementModification: classModification]
]

{ #category : 'moves' }
RwPackageSetModification >> updateForClassMoves [

	| classAdditions classRemovals |
	classAdditions := self findAddedClasses.
	classRemovals := self findRemovedClasses.

	"Any keys that match between added and removed should be considered a move."
	classAdditions keysAndValuesDo: 
			[:key :addition |
			| removal |
			removal := classRemovals at: key ifAbsent: [nil].
			removal ifNotNil: [self updateForClassMoveFrom: removal to: addition]]
]

{ #category : 'private - moves' }
RwPackageSetModification >> updateForTraitMoveFrom: removal to: addition [
	"Transform the given removal and addition to a move."

	| oldDefinition newDefinition traitModification |
	oldDefinition := (removal traitsModification
				modificationOf: removal classKey) before.
	newDefinition := (addition traitsModification
				modificationOf: addition traitKey) after.

	"Delete the removal and the addition."
	removal traitsModification removeModificationOf: removal traitKey.
	addition traitsModification removeModificationOf: addition traitKey.

	"Record the move."
	movedTraits add: (RwTraitMove
				traitBefore: oldDefinition
				traitAfter: newDefinition
				packageBefore: removal packageDefinition
				packageAfter: addition packageDefinition).

	"Does the class have other modifications that need to be recorded?"
	traitModification := newDefinition compareAgainstBase: oldDefinition.
	traitModification isEmpty
		ifFalse: 
			[addition traitsModification addElementModification: traitModification]
]

{ #category : 'moves' }
RwPackageSetModification >> updateForTraitMoves [

	| traitAdditions traitRemovals |
	traitAdditions := self findAddedTraits.
	traitRemovals := self findRemovedTraits.

	"Any keys that match between added and removed should be considered a move."
	traitAdditions keysAndValuesDo: 
			[:key :addition |
			| removal |
			removal := traitRemovals at: key ifAbsent: [nil].
			removal ifNotNil: [self updateForTraitMoveFrom: removal to: addition]]
]

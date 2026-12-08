"
An entry of a PubGrub partial solution (RwPubGrubPartialSolution): a term (an RwPubGrubTerm) taken to be true, at a decision level. A decision selects one version of a package and has no cause; a derivation follows from its cause, an RwPubGrubIncompatibility. The index is the assignment's position in the partial solution.
"
Class {
	#name : 'RwPubGrubAssignment',
	#superclass : 'Object',
	#instVars : [
		'term',
		'decisionLevel',
		'cause',
		'index'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwPubGrubAssignment class >> term: anRwPubGrubTerm decisionLevel: anInteger cause: anIncompatibilityOrNil index: anIndex [

	^ self new
		setTerm: anRwPubGrubTerm decisionLevel: anInteger cause: anIncompatibilityOrNil index: anIndex;
		yourself

]

{ #category : 'accessing' }
RwPubGrubAssignment >> cause [

	^ cause

]

{ #category : 'accessing' }
RwPubGrubAssignment >> decisionLevel [

	^ decisionLevel

]

{ #category : 'accessing' }
RwPubGrubAssignment >> index [

	^ index

]

{ #category : 'testing' }
RwPubGrubAssignment >> isDecision [

	^ cause isNil

]

{ #category : 'printing' }
RwPubGrubAssignment >> printOn: aStream [

	aStream
		print: term;
		nextPutAll: (self isDecision ifTrue: [ ' (decision at ' ] ifFalse: [ ' (derived at ' ]);
		print: decisionLevel;
		nextPut: $)

]

{ #category : 'private' }
RwPubGrubAssignment >> setTerm: anRwPubGrubTerm decisionLevel: anInteger cause: anIncompatibilityOrNil index: anIndex [

	term := anRwPubGrubTerm.
	decisionLevel := anInteger.
	cause := anIncompatibilityOrNil.
	index := anIndex

]

{ #category : 'accessing' }
RwPubGrubAssignment >> term [

	^ term

]

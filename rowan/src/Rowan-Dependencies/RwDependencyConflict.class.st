"
Signalled by RwDependencyResolver when no set of pins satisfies every dependency. Its #explanation names the requirements that conflict: the dependencies that declared them and the versions they need.
"
Class {
	#name : 'RwDependencyConflict',
	#superclass : 'Error',
	#instVars : [
		'explanation'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'accessing' }
RwDependencyConflict >> explanation [

	^ explanation

]

{ #category : 'accessing' }
RwDependencyConflict >> explanation: aString [

	explanation := aString

]

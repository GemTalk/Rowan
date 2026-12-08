"
The load spec set read for a top-level project that has #dependencies (see RwResolvedProjectComponentVisitorV2): an RwLoadSpecSet that attaches its RwDependencyLoad to the project set it reads, so that the load is recorded once that project set has changed the image.
"
Class {
	#name : 'RwDependencyLoadSpecSet',
	#superclass : 'RwLoadSpecSet',
	#instVars : [
		'dependencyLoad'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'instance creation' }
RwDependencyLoadSpecSet class >> forLoad: anRwDependencyLoad [

	^ self new
		setDependencyLoad: anRwDependencyLoad;
		yourself

]

{ #category : 'accessing' }
RwDependencyLoadSpecSet >> dependencyLoad [

	^ dependencyLoad

]

{ #category : 'actions' }
RwDependencyLoadSpecSet >> read [

	^ dependencyLoad attachTo: super read

]

{ #category : 'actions' }
RwDependencyLoadSpecSet >> read: platformConditionalAttributes [

	^ dependencyLoad attachTo: (super read: platformConditionalAttributes)

]

{ #category : 'private' }
RwDependencyLoadSpecSet >> setDependencyLoad: anRwDependencyLoad [

	dependencyLoad := anRwDependencyLoad

]

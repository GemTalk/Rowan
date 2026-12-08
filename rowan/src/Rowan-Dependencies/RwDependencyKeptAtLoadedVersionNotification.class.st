"
Signalled while a top-level project is read for loading, when one of its dependencies stays at the version loaded although the top-level project's lock file pins another: another loaded top-level project requires the dependency, and the version loaded satisfies the new load too. Rowan never changes a dependency under another application.

Unhandled, it writes its messageText to the log (see the GemStone extension) and the load goes on.
"
Class {
	#name : 'RwDependencyKeptAtLoadedVersionNotification',
	#superclass : 'Notification',
	#instVars : [
		'projectName',
		'requiredByNames'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'signalling' }
RwDependencyKeptAtLoadedVersionNotification class >> signalFor: aProjectName requiredBy: someProjectNames text: aString [

	^ self new
		setProjectName: aProjectName requiredByNames: someProjectNames;
		signal: aString

]

{ #category : 'accessing' }
RwDependencyKeptAtLoadedVersionNotification >> projectName [
	"The name of the dependency that stays at the version loaded"

	^ projectName

]

{ #category : 'accessing' }
RwDependencyKeptAtLoadedVersionNotification >> requiredByNames [
	"The names of the other top-level projects that require it"

	^ requiredByNames

]

{ #category : 'private' }
RwDependencyKeptAtLoadedVersionNotification >> setProjectName: aProjectName requiredByNames: someProjectNames [

	projectName := aProjectName.
	requiredByNames := someProjectNames

]

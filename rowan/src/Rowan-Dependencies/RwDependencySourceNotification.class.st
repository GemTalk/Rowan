"
Signalled once by a load of a project that has #dependencies, to ask for the RwDependencySource to resolve and fetch them from. It is resumed with the source; unhandled, it answers the default source (an RwGitDependencySource on GemStone, whose cache is under ROWAN_PROJECTS_HOME).

projectRoot is the top-level project's root directory, against which relative #localPath dependencies are resolved.

Handle it to use another source or cache, as tests do: [ ... load ... ] on: RwDependencySourceNotification do: [ :notification | notification resume: aSource ].
"
Class {
	#name : 'RwDependencySourceNotification',
	#superclass : 'Notification',
	#instVars : [
		'projectRoot'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'accessing' }
RwDependencySourceNotification >> projectRoot [
	"The root directory of the top-level project being loaded"

	^ projectRoot

]

{ #category : 'accessing' }
RwDependencySourceNotification >> projectRoot: aDirectory [

	projectRoot := aDirectory

]

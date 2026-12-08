"
Signalled once a top-level project has loaded for each loaded project it required when it was loaded before, but requires no longer: it has left the top-level project's #dependencies (and those of its dependencies). The project stays loaded, and no longer lists the top-level project in its requiredBy; unloading it is a separate, explicit action.

Unhandled, it writes its messageText to the log (see the GemStone extension) and the load goes on.
"
Class {
	#name : 'RwDependencyNoLongerRequiredNotification',
	#superclass : 'Notification',
	#instVars : [
		'projectName',
		'requiredByName'
	],
	#category : 'Rowan-Dependencies'
}

{ #category : 'signalling' }
RwDependencyNoLongerRequiredNotification class >> signalFor: aProjectName requiredBy: aTopLevelProjectName [

	^ self new
		setProjectName: aProjectName requiredByName: aTopLevelProjectName;
		signal:
				aProjectName printString , ' is no longer required by ' , aTopLevelProjectName printString
						, '; it stays loaded'

]

{ #category : 'accessing' }
RwDependencyNoLongerRequiredNotification >> projectName [
	"The name of the project that stays loaded"

	^ projectName

]

{ #category : 'accessing' }
RwDependencyNoLongerRequiredNotification >> requiredByName [
	"The name of the top-level project that no longer requires it"

	^ requiredByName

]

{ #category : 'private' }
RwDependencyNoLongerRequiredNotification >> setProjectName: aProjectName requiredByName: aTopLevelProjectName [

	projectName := aProjectName.
	requiredByName := aTopLevelProjectName

]

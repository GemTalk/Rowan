Extension { #name : 'RwDependencyKeptAtLoadedVersionNotification' }

{ #category : '*rowan-gemstone-dependencies' }
RwDependencyKeptAtLoadedVersionNotification >> defaultAction [
	"Unhandled, report to the log and go on with the load"

	GsFile gciLogServer: self messageText.
	^ nil

]

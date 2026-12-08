Extension { #name : 'RwDependencySourceNotification' }

{ #category : '*rowan-gemstone-dependencies' }
RwDependencySourceNotification >> defaultAction [
	"Unhandled, answer a git source whose cache is under ROWAN_PROJECTS_HOME"

	| source |
	source := RwGitDependencySource new.
	self projectRoot ifNotNil: [ :directory | source projectRoot: directory ].
	^ source

]

"
Tests for the #dependencies of a component (the dependencies it uses) and RwComponentDependencyReference. Which components' dependencies a load uses is tested in RwDependencyLoadTest.
"
Class {
	#name : 'RwComponentDependenciesTest',
	#superclass : 'TestCase',
	#category : 'Rowan-Tests-Dependencies'
}

{ #category : 'private' }
RwComponentDependenciesTest >> roundTrip: aComponent [

	^ STON fromString: (STON toString: aComponent)

]

{ #category : 'tests' }
RwComponentDependenciesTest >> testComponentRoundTrip [

	{RwLoadComponent.
	RwSubcomponent.
	RwSimpleProjectLoadComponentV2} do: [ :componentClass | 
		| component copy |
		component := componentClass newNamed: 'Core'.
		component dependencies: #('Money' 'STON/Core').
		self assert: component dependencies equals: #('Money' 'STON/Core').
		copy := self roundTrip: component.
		self assert: copy dependencies equals: #('Money' 'STON/Core').
		self assert: copy equals: component.
		self assert: copy hash equals: component hash.
		self assert: component copy dependencies equals: #('Money' 'STON/Core').
		copy dependencies: #('Money').
		self deny: copy = component ]

]

{ #category : 'tests' }
RwComponentDependenciesTest >> testComponentWithoutDependenciesUnchanged [

	{RwLoadComponent.
	RwSubcomponent.
	RwSimpleProjectLoadComponentV2} do: [ :componentClass | 
		| component |
		component := componentClass newNamed: 'Core'.
		self assert: component dependencies equals: #().
		self deny: ((STON toString: component) includesString: 'dependencies').
		component dependencies: #('Money').
		component dependencies: #().
		self assert: component dependencies equals: #().
		self deny: ((STON toString: component) includesString: 'dependencies') ]

]

{ #category : 'tests' }
RwComponentDependenciesTest >> testHashWithoutDependenciesUnchanged [
	"Sets of components iterate in hash order, which decides the order preload doits run in (see RwRowanSample9Test >> testSpec_0023_1), so dependencies must not change the hash of a component without any"

	{RwLoadComponent.
	RwSubcomponent.
	RwSimpleProjectLoadComponentV2} do: [ :componentClass | 
		| component hashBefore |
		component := componentClass newNamed: 'Core'.
		hashBefore := component hash.
		component dependencies: #('Money').
		self deny: component hash = hashBefore.
		component dependencies: #().
		self assert: component hash equals: hashBefore ]

]

{ #category : 'tests' }
RwComponentDependenciesTest >> testReferenceParsing [

	| reference |
	reference := RwComponentDependencyReference fromString: 'Money'.
	self assert: reference identity equals: 'Money'.
	self assert: reference componentName isNil.
	reference := RwComponentDependencyReference fromString: 'STON/Core'.
	self assert: reference identity equals: 'STON'.
	self assert: reference componentName equals: 'Core'.
	self assert: reference equals: (RwComponentDependencyReference fromString: 'STON/Core').
	self deny: reference = (RwComponentDependencyReference fromString: 'STON').
	self assert: reference asString equals: 'STON/Core'.
	#('' '/Core' 'STON/') do: [ :each | 
		self should: [ RwComponentDependencyReference fromString: each ] raise: Error ]

]

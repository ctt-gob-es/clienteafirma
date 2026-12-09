package es.gob.afirma.standalone.signdetails;

import es.gob.afirma.core.signers.AdESPolicy;

public class SignaturePolicy {

	String name;
	AdESPolicy policy;
	boolean implied;

	public SignaturePolicy(final String name, final AdESPolicy policy) {
		this(name, policy, false);
	}

	public SignaturePolicy(final String name, final AdESPolicy policy, final boolean implied) {
		this.name = name;
		this.policy = policy;
		this.implied = implied;
	}
	public String getName() {
		return this.name;
	}
	public void setName(final String name) {
		this.name = name;
	}
	public AdESPolicy getPolicy() {
		return this.policy;
	}
	public void setPolicy(final AdESPolicy policy) {
		this.policy = policy;
	}
	public boolean isImplied() {
		return this.implied;
	}

}

package jp.co.future.uroborosql.bean;

/**
 * 複数列IN句の条件指定に使用するキーBean。<br>
 * フィールドの宣言順（productId, productName）が列の並び順になる。
 */
public class ProductKey {
	private final Integer productId;
	private final String productName;

	public ProductKey(final Integer productId, final String productName) {
		this.productId = productId;
		this.productName = productName;
	}

	public Integer getProductId() {
		return productId;
	}

	public String getProductName() {
		return productName;
	}
}

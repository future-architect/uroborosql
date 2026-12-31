package jp.co.future.uroborosql;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.nio.file.Paths;
import java.util.List;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.bean.ProductKey;
import jp.co.future.uroborosql.model.Product;

public class SqlEntityDeleteTest extends AbstractDbTest {

	@Test
	void testCountByInstance() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		agent.required(() -> {
			var product = new Product();
			product.setProductId(0);
			assertThat(agent.delete(product), is(1));
		});
	}

	@Test
	void testCountByClass() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		agent.required(() -> {
			assertThat(agent.delete(Product.class).equal("productId", 1).count(), is(1));
		});
	}

	/**
	 * 複数列に対するin条件を指定した削除処理のテストケース。
	 */
	@Test
	void testCountByClassMultiColumnIn() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		agent.required(() -> {
			assertThat(agent.delete(Product.class)
					.in(List.of(new ProductKey(0, "商品名0"), new ProductKey(1, "商品名1")))
					.count(), is(2));
			assertThat(agent.query(Product.class).count(), is(0L));
		});
	}

	@Test
	void testDeleteAndReturn() {
		// 事前条件
		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

		agent.required(() -> {
			var product = new Product();
			product.setProductId(1);
			assertThat(agent.deleteAndReturn(product), is(product));
		});
	}

	@Test
	void testDeleteThrowException() {
		assertThrows(IllegalArgumentException.class, () -> {
			// 事前条件
			cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));

			agent.required(() -> {
				var product = new Product();
				product.setProductId(1);
				agent.delete(Stream.of(product));
			});
		});
	}

	@Test
	void testContextAttrs() {
		var delete = agent.delete(Product.class);
		delete.contextAttrs().put("dummyValue", Integer.MAX_VALUE);
		assertThat(delete.contextAttrs().get("dummyValue"), is(Integer.MAX_VALUE));
	}

}

package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import com.mojang.serialization.Codec;
import com.mojang.serialization.DataResult;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import io.netty.buffer.ByteBuf;
import io.netty.handler.codec.DecoderException;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.UUIDUtil;
import net.minecraft.network.codec.StreamCodec;

import java.util.UUID;

public record SleepingBagDeployment(GlobalPos backpack, BlockPos head, Direction facing, UUID id) {
	public static final Codec<SleepingBagDeployment> CODEC = RecordCodecBuilder
			.<SleepingBagDeployment>create(instance -> instance.group(GlobalPos.CODEC.fieldOf("backpack").forGetter(SleepingBagDeployment::backpack),
					BlockPos.CODEC.fieldOf("head").forGetter(SleepingBagDeployment::head),
					Direction.CODEC.fieldOf("facing").forGetter(SleepingBagDeployment::facing),
					UUIDUtil.CODEC.fieldOf("id").forGetter(SleepingBagDeployment::id)).apply(instance, SleepingBagDeployment::new))
			.validate(value -> value.isValid() ? DataResult.success(value) : DataResult.error(() -> "Invalid sleeping bag deployment"));
	public static final StreamCodec<ByteBuf, SleepingBagDeployment> STREAM_CODEC = StreamCodec.composite(GlobalPos.STREAM_CODEC,
			SleepingBagDeployment::backpack, BlockPos.STREAM_CODEC, SleepingBagDeployment::head, Direction.STREAM_CODEC, SleepingBagDeployment::facing,
			UUIDUtil.STREAM_CODEC, SleepingBagDeployment::id, (backpack, head, facing, id) -> {
				SleepingBagDeployment deployment = new SleepingBagDeployment(backpack, head, facing, id);
				if (!deployment.isValid()) {
					throw new DecoderException("Invalid sleeping bag deployment");
				}
				return deployment;
			});

	public BlockPos foot() {
		return head.relative(facing.getOpposite());
	}

	boolean isValid() {
		BlockPos owner = backpack.pos();
		if (!facing.getAxis().isHorizontal() || owner.getY() != head.getY()) {
			return false;
		}
		BlockPos foot = foot();
		return !owner.equals(head) && !owner.equals(foot) && (adjacent(owner, head) || adjacent(owner, foot));
	}

	private static boolean adjacent(BlockPos first, BlockPos second) {
		return Math.abs((long) first.getX() - second.getX()) + Math.abs((long) first.getZ() - second.getZ()) == 1;
	}
}
